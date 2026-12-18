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
//! ```
//!
//! The array handle is cloned onto the stack only to be dropped again by the
//! append: two reference-count round trips of a GC node (with the cycle
//! collector's drop bookkeeping), plus two more dispatches, per string
//! appended. JSON::Fast appends three or more strings per value it encodes.
//!
//! When the `GetLexFree` arm sees this run, [`Interpreter::try_push_s_lexfree`]
//! appends through the array the slot's cell holds, borrowed under the cell's
//! own lock (`Value::with_deref`), so no handle is cloned or dropped, and
//! pushes the string as the op's result. It answers only when every op would
//! take the fast path it takes on its own: both free-variable reads are
//! served from their filled slots under the same guards (`GetLexFree`), the
//! value is a `Str` (a constant, or a scalar's content), and the array is a
//! plain `array[str]` list store (`push_s_onto_list_store`: the same
//! condition and the same append). The `NqpOp` arm's other effects are
//! applied in the same order: its source-line sync, then the callsite-line
//! clear and the dispatch tally. Its `use fatal` check has nothing to explode
//! on, since neither operand is a `Failure`. Anything else -- including the
//! per-op diagnostics or the profiler being on, both of which count ops one
//! by one -- declines before touching any state, and the ops run one at a
//! time.
//!
//! As for `vm_istype_branch.rs`, answering the run at its first op equals
//! running its ops in sequence when the caller runs ops in sequence (the
//! JIT's `step` shims enter through `Interpreter::exec_one_single`, where the
//! arm does not look ahead; the JIT compiles a run of this shape to its own
//! shim, `get_lex_free_or_push_s`, and branches past the run when the shim
//! answered it, as for a borrowed call) and no range ends inside the run: neither a `LoadConst` nor a
//! `GetLexFree` followed by an op that takes two operands, nor that op
//! itself, can begin a range, which starts a statement or expression of its
//! own. The sink usually after the run is left to run as itself, because it
//! can belong to the code after a range (a `for` body's last statement keeps
//! its value, and the loop statement's own sink follows the body). Evaluation
//! order is unchanged: the value operand is a constant or a plain read, so
//! nothing runs between the two reads that could rebind either variable.

use super::*;
use crate::opcode::LexFreeKind;

/// The `nqp::push_s` op's id, resolved once.
// Cost: O(1) after the first call.
fn push_s_id() -> Option<u16> {
    static PUSH_S: std::sync::OnceLock<Option<u16>> = std::sync::OnceLock::new();
    *PUSH_S.get_or_init(|| crate::runtime::nqp_op_ids::nqp_op_id("push_s"))
}

/// Whether the ops at `ip` have the shape [`Interpreter::try_push_s_lexfree`]
/// answers: `GetLexFree{Array}; LoadConst|GetLexFree{Scalar}; NqpOp{push_s,
/// 2}`. Its run then ends at `ip + 3`. The JIT reads it to branch past the
/// run when its shim answered it (`vm_jit_compile::push_s_lexfree_skip`).
// Cost: O(1).
pub(super) fn push_s_lexfree_shape(code: &CompiledCode, ip: usize) -> bool {
    matches!(
        code.ops.get(ip),
        Some(OpCode::GetLexFree {
            kind: LexFreeKind::Array,
            ..
        })
    ) && matches!(
        code.ops.get(ip + 1),
        Some(
            OpCode::LoadConst(_)
                | OpCode::GetLexFree {
                    kind: LexFreeKind::Scalar,
                    ..
                }
        )
    ) && matches!(
        code.ops.get(ip + 2),
        Some(&OpCode::NqpOp { id, arity: 2 }) if Some(id) == push_s_id()
    )
}

impl Interpreter {
    /// Run a `GetLexFree{@out}; LoadConst|GetLexFree; NqpOp{push_s}` run
    /// starting at `ip`: the ip after the run, or `None` (with no state
    /// touched) when any op would leave its fast path.
    // Cost: O(1) amortized (one append).
    #[inline(never)]
    pub(super) fn try_push_s_lexfree(
        &mut self,
        code: &CompiledCode,
        slot: u32,
        name_idx: u32,
        ip: usize,
    ) -> Option<usize> {
        if !push_s_lexfree_shape(code, ip)
            || !crate::vm::vm_op_diag::per_op_diagnostics_known_off()
            || crate::vm::vm_poll::profiler_armed()
        {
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
            if !crate::vm::vm_lexsub_free_slot::lex_free_servable(target, LexFreeKind::Array)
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
        self.stack.push(val);
        Some(ip + 3)
    }
}
