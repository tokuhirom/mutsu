//! The front of a frame-lexical call (ADR-0113): a call of a `my sub` with
//! plain positional arguments, or with none, runs the routine's TRIR chunk or
//! light bind on the operand stack.
//!
//! The ordinary path (`exec_frame_lexical_call`) moves the arguments into a
//! list, spreads slips, strips the callsite-line marker, fetches `Proxy`
//! arguments and threads junctions. For a call that has none of those it
//! reaches the same two doors with the same arguments, so this front asks
//! once whether any is there. The site names its routine at compile time
//! (`lexical_routine_at`), so there is no resolution to vouch for, and what is
//! left to ask is the routine's wrap chain. Any "no" returns `None` with
//! nothing touched.

use super::*;
use crate::opcode::StaticArgTypes;
use crate::runtime::StaticCallSite;
use crate::runtime::call_site::CallSite;
use crate::value::FunctionDefHostExt;

impl Interpreter {
    /// Run the call at `code` by constant `name_idx` through the front when
    /// its chunk lists the callee as a frame-lexical routine.
    // Cost: O(a) checks plus the callee's body, a = arguments.
    pub(super) fn try_frame_lexical_front(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
        arity: u32,
        arg_sources_idx: Option<u32>,
        static_arg_types: StaticArgTypes,
        compiled_fns: &CompiledFns,
    ) -> Option<Result<(), RuntimeError>> {
        let r = code.lexical_routine_at(name_idx)?;
        // `f()` carries the parser's callsite-line marker as its only
        // argument. It is set aside, and put back when the front declines.
        let line = (arity == 1)
            .then(|| self.stack.last())
            .flatten()
            .filter(|v| v.is_any_pair_value())
            .and_then(|v| Self::callsite_line_of_view(&v.view()));
        let marker = if line.is_some() {
            self.stack.pop()
        } else {
            None
        };
        let done = self.run_frame_lexical_front(
            code,
            r,
            (arity as usize - usize::from(marker.is_some()), line),
            arg_sources_idx,
            static_arg_types,
            compiled_fns,
        );
        if done.is_none()
            && let Some(marker) = marker
        {
            self.stack.push(marker);
        }
        done
    }

    /// [`Self::try_frame_lexical_front`] for the routine `r` with `arity`
    /// arguments on the stack, called from `line` when the site says so.
    // Cost: as the caller's.
    fn run_frame_lexical_front(
        &mut self,
        code: &CompiledCode,
        r: crate::opcode::FrameLexicalRef,
        (arity, line): (usize, Option<i64>),
        arg_sources_idx: Option<u32>,
        static_arg_types: StaticArgTypes,
        compiled_fns: &CompiledFns,
    ) -> Option<Result<(), RuntimeError>> {
        if self.stack.len() < arity
            || static_arg_types.owed_arg_consumer()
            || static_arg_types.owed_arg_result()
            || self.in_lvalue_assignment
            || !self.async_state.task_park.active.is_empty()
            // A TRIR caller's hand-over belongs to the ordinary path.
            || self.trir.pending_activation.is_some()
        {
            return None;
        }
        let kinds = crate::vm::vm_call_helpers::stack_arg_kinds(code, arg_sources_idx);
        if kinds.named || kinds.slip {
            return None;
        }
        let start = self.stack.len() - arity;
        // A Pair is a callsite-line marker, or an argument the ordinary path
        // inspects first.
        if self.stack[start..].iter().any(|v| {
            if v.is_varref() || v.is_container_ref() {
                Self::extract_junction_from_arg(v).is_some()
                    || super::vm_call_helpers::bound_proxy(v).is_some()
            } else {
                v.is_junction_value() || v.is_any_pair_value() || v.is_proxy_value()
            }
        }) {
            return None;
        }
        self.sync_world_wraps();
        self.sync_world_tokens();
        let target = self.lexicals.frame_lexical_routines.get(&r)?;
        if target
            .def
            .as_ref()
            .is_some_and(|def| def.routine_cell().has_wrappers())
        {
            return None;
        }
        let name_sym = target.name;
        let cf = Arc::clone(&target.cf);
        if line.is_some() {
            self.set_pending_callsite_line(line);
        }
        // The routine's body resolves its own nested subs from its own table.
        let fns = cf.compiled_fns.as_deref().unwrap_or(compiled_fns);
        // The free variables of a frame-lexical routine are its declaring
        // activation's, so one without parameters needs no more to run its
        // chunk (`zero_param_trir_ok` guards the calls that say no such thing).
        let trir = if cf.trir.is_some() {
            self.try_call_trir_as(&cf, start, Some(code), fns, true)
        } else {
            None
        };
        let result = match trir {
            Some(done) => done,
            None => {
                let name = name_sym.as_str();
                if arity == 0 && super::vm_call_zero_param::is_cached_zero_param_routine(&cf, name)
                {
                    self.call_compiled_function_fast(&cf, name, name_sym, fns)
                } else if self.is_positional_light_call_eligible(
                    &cf,
                    name,
                    arity,
                    &self.stack[start..],
                    Some(code),
                ) {
                    let site = CallSite::of_op(
                        StaticCallSite::of(code, static_arg_types),
                        arg_sources_idx,
                        kinds,
                        // Only multi-candidate ranking reads the literal mask.
                        0,
                    );
                    self.call_compiled_function_positional_light_at(
                        &cf,
                        start,
                        fns,
                        (name, name_sym),
                        Some(code),
                        &site,
                    )
                } else {
                    return None;
                }
            }
        };
        crate::vm::vm_stats::record_function_dispatch();
        let result = match result {
            Ok(v) if v.is_proxy_value() => {
                self.maybe_fetch_rw_proxy(v, cf.fetches_returned_proxy())
            }
            done => done,
        };
        // Captured-outer and `is rw` writes the callee recorded reach the
        // caller's slots on either exit, as on the ordinary path.
        self.apply_pending_rw_writeback(code);
        Some(result.map(|value| self.stack.push(value)))
    }
}
