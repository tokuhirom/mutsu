//! The routine half of the light closure call (`vm_closure_light_call.rs`,
//! ADR-23784): what an anonymous `sub`, or a named one called through its code
//! value, has that a block does not. Its frame is a routine boundary, so it
//! owns `$_`, `$/` and `$!`, and a `return` or `fail` aimed at it ends there.
//!
//! Every step mirrors `call_compiled_closure_in_unit`'s `cc.is_routine` arms.

use crate::opcode::CompiledCode;
use crate::runtime::Interpreter;
use crate::value::{RuntimeError, SubData, Value};

/// How the body of a light routine call ended.
pub(super) struct RoutineExit {
    pub(super) result: Result<Value, RuntimeError>,
    /// The value is a `fail`'s Failure, which no return spec checks.
    pub(super) failed: bool,
}

impl Interpreter {
    /// Push the frame of the routine `data`, as the general closure entry
    /// pushes it.
    // Cost: O(1) amortized, plus `bind_lexsub_call_cells`.
    pub(super) fn push_light_closure_routine_frame(&mut self, data: &SubData, cc: &CompiledCode) {
        let code_id = cc as *const CompiledCode as usize;
        self.push_routine_with_visibility(
            data.package,
            super::vm_return_check_frame::frame_name(data.name),
            self.current_source_line(),
            self.executing_source_file_sym(),
            data.source_file,
            false,
            code_id,
            false,
        );
        self.bind_lexsub_call_cells(code_id, data.name, Some(&data.env));
        self.set_top_routine_callable_id(data.id);
        if cc.is_hidden_from_backtrace {
            self.hide_top_routine_from_backtrace();
        }
    }

    /// The outcome of a light routine body that raised `e`: a `return`,
    /// `leave`, `succeed` or `fail` that ends this routine is its value, and
    /// anything else goes on to the caller. Runs while the routine's frame is
    /// still pushed.
    // Cost: O(1), plus building the Failure of a `fail`.
    pub(super) fn light_routine_exit(
        &mut self,
        data: &SubData,
        cc: &CompiledCode,
        mut e: RuntimeError,
        routine_base: usize,
    ) -> RoutineExit {
        let value = |v: Option<Value>| RoutineExit {
            result: Ok(v.unwrap_or(Value::NIL)),
            failed: false,
        };
        if e.is_leave {
            let ends_here = if let Some(target) = e.leave_callable_id() {
                target == data.id
            } else if let Some(target) = e.leave_routine() {
                target == crate::qualified::qualified(data.package, data.name).as_str()
            } else {
                e.label.is_none()
            };
            if ends_here {
                return value(e.return_value.take());
            }
        } else if e.is_succeed() && !cc.lets_succeed_through(&e) {
            // The clause is this routine's: a `given` around the call goes on.
            self.topic_state.set_when_matched(false);
            return value(e.return_value.take());
        } else if e.return_value.is_some()
            && !e.is_supply_body_done()
            && !e.is_yield_signal()
            && !cc.lets_succeed_through(&e)
        {
            if e.return_target()
                .is_none_or(|target| target.names(Some(data.id), self.invocation_at(routine_base)))
            {
                return value(e.return_value.take());
            }
        } else if e.is_fail()
            && !e.fail_passes_frame(Some(data.id), self.invocation_at(routine_base))
        {
            return RoutineExit {
                result: Ok(self.fail_error_to_failure_value(&e)),
                failed: true,
            };
        }
        RoutineExit {
            result: Err(e),
            failed: false,
        }
    }

    /// Whether the light call can stand in for the general entry's routine
    /// frame: a method's code object shows itself in a backtrace as what it
    /// was declared as, which the light frame does not record.
    // Cost: O(1), one env probe.
    pub(super) fn light_routine_admits(data: &SubData) -> bool {
        data.env
            .get_sym(crate::sym!("__mutsu_callable_type"))
            .is_none()
            && !data.is_bare_block
    }
}
