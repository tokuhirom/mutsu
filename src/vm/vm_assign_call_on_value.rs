//! `callable(args) = value` in the VM (`OpCode::AssignCallOnValue`, #21252).
//!
//! Raku calls an object through its `CALL-ME`, so `$obj(...) = v` assigns
//! into whatever an `is rw` `CALL-ME` hands back: an attribute's container or
//! a `Proxy` (Hash::MultiValue's `%t('b') = 8, 9`). The call is made exactly
//! as `OpCode::CallOnValue` makes it, which already returns that container
//! untouched, and the value is then written through it.
//!
//! A routine or method object keeps the routine-lvalue rules it had when the
//! whole write was the `ASSIGN_CALLABLE` runtime builtin: those decide from
//! the routine's `is rw`/`is raw` traits and run it in lvalue context
//! (`Interpreter::assign_callable_lvalue_with_values`).

use super::*;
use crate::lvalue_call::LvalueCallForm;
use crate::runtime::AssignedCall;

impl Interpreter {
    /// Pop `[callable, args, value]`, make the call and assign `value` into
    /// what it returns, pushing the assignment's result.
    // Cost: O(a) plus the callee's body and the store, a = call arguments.
    pub(super) fn exec_assign_call_on_value_op(
        &mut self,
        compiled_fns: &CompiledFns,
    ) -> Result<(), RuntimeError> {
        let (Some(value), Some(call_args), Some(callable)) =
            (self.stack.pop(), self.stack.pop(), self.stack.pop())
        else {
            return Err(RuntimeError::new(
                "Interpreter stack underflow in AssignCallOnValue",
            ));
        };
        if let Some(call) = AssignedCall::from_operands(&callable, &call_args) {
            let result = self.store_into_assigned_call(call, value)?;
            self.stack.push(result);
            return Ok(());
        }
        let args = Self::sub_call_args_from_value(Some(&call_args));
        let bare = self.dispatch.call_site_bare_args;
        let made = self.with_bare_call(bare, |vm| {
            vm.run_assigned_callable(callable, args, compiled_fns)
        })?;
        let result = match made {
            Ok(call) => self.store_into_assigned_call(call, value)?,
            Err((callable, args)) => {
                self.assign_callable_lvalue_with_values(callable, args, value)?
            }
        };
        self.stack.push(result);
        Ok(())
    }

    /// Make the call on the left of `callable(args) = value`. The operands
    /// come back when they are no plain routine call (a `Method` object, whose
    /// store goes by its invocant).
    // Cost: O(a) plus the callee's body, a = call arguments.
    fn run_assigned_callable(
        &mut self,
        callable: Value,
        args: Vec<Value>,
        compiled_fns: &CompiledFns,
    ) -> Result<Result<AssignedCall, (Value, Vec<Value>)>, RuntimeError> {
        // A callee read through a container is invoked through what it holds,
        // as `CallOnValue` does.
        let callable = match callable.view() {
            ValueView::HashEntryRef { .. } => callable.hash_entry_read(),
            ValueView::ContainerRef(_) => callable.into_deref(),
            _ => callable,
        };
        if calls_through_call_me(&callable) {
            self.lexicals.readonly_rw_tail = None;
            let result = self.vm_call_on_value(callable, args, Some(compiled_fns))?;
            let readonly = self.lexicals.refuse_readonly_rw_tail(&result).is_err();
            return Ok(Ok(AssignedCall::of_routine(result, true, readonly)));
        }
        if let Some(sub) = callable.as_sub()
            && sub.is_bare_block
            && sub.params.is_empty()
            && !args.is_empty()
            && args.iter().all(is_bare_value)
        {
            // `$_` is bound to the value itself, which `$block(5) = 7` may
            // not write to.
            let site = super::vm_closure_dispatch::TopicArgSite {
                bare: true,
                ..Default::default()
            };
            let result = self.vm_call_on_value_at(callable, args, Some(compiled_fns), site)?;
            return Ok(Ok(AssignedCall::of_routine(result, true, false)));
        }
        match callable.view() {
            ValueView::Sub(_) => self.run_assigned_sub_value(callable, args).map(Ok),
            _ => Ok(Err((callable, args))),
        }
    }

    /// The routine a `&name` variable of this frame or the environment holds,
    /// for `name(...) = value`.
    // Cost: O(l), l = the frame's locals.
    pub(super) fn assigned_code_variable(&self, code: &CompiledCode, name: &str) -> Option<Value> {
        let name = format!("&{name}");
        self.locals_get_by_name(code, &name)
            .or_else(|| self.env().get(&name).cloned())
            .filter(|v| {
                matches!(
                    v.view(),
                    ValueView::Sub(_) | ValueView::WeakSub(_) | ValueView::Routine { .. }
                )
            })
    }

    /// `OpCode::RunAssignedCall`: make the call whose operands are on the
    /// stack and leave its answer for the assignment that follows. Operands of
    /// a call that is made with the store stay as they are.
    // Cost: O(a) plus the callee's body, a = call arguments.
    pub(super) fn exec_run_assigned_call_op(
        &mut self,
        code: &CompiledCode,
        compiled_fns: &CompiledFns,
        form: LvalueCallForm,
    ) -> Result<(), RuntimeError> {
        let (Some(args), Some(callee)) = (self.stack.pop(), self.stack.pop()) else {
            return Err(RuntimeError::new(
                "Interpreter stack underflow in RunAssignedCall",
            ));
        };
        let bare = self.dispatch.call_site_bare_args;
        let call = self.with_bare_call(bare, |vm| {
            vm.run_assigned_call(code, compiled_fns, form, &callee, &args)
        })?;
        match call {
            Some(call) => {
                self.apply_pending_rw_writeback(code);
                if form == LvalueCallForm::AssignMethod {
                    self.stack.pop();
                    self.stack.push(Value::NIL);
                }
                self.stack.extend(call.into_operands());
            }
            None => self.stack.extend([callee, args]),
        }
        Ok(())
    }

    /// Make the call `callee(args)` of an assignment. `None` when it is made
    /// with the store.
    // Cost: O(a) plus the callee's body, a = call arguments.
    fn run_assigned_call(
        &mut self,
        code: &CompiledCode,
        compiled_fns: &CompiledFns,
        form: LvalueCallForm,
        callee: &Value,
        args: &Value,
    ) -> Result<Option<AssignedCall>, RuntimeError> {
        Ok(match form {
            LvalueCallForm::AssignMethod => {
                let invocant = self.stack.last().cloned().unwrap_or(Value::NIL);
                loan_env!(self, run_assigned_method(&invocant, callee, args))?
            }
            LvalueCallForm::AssignNamedSub => {
                let name = callee.to_string_value();
                let call_args = Self::sub_call_args_from_value(Some(args));
                match self.assigned_code_variable(code, &name) {
                    // (The two that splice their first argument's own variable
                    // and `undefine` store by rules of their own.)
                    _ if matches!(name.as_str(), "undefine" | "substr-rw" | "subbuf-rw") => None,
                    Some(callable) => self
                        .run_assigned_callable(callable, call_args, compiled_fns)?
                        .ok(),
                    // An `EVAL` writes the variables of this frame by name.
                    None if super::vm_call_dispatch::is_interpreter_carrier_function(&name) => {
                        let carrier = self.coherence.begin_carrier();
                        let ran = loan_env!(self, run_assigned_named_sub(&name, call_args));
                        let written = self.coherence.end_carrier(carrier);
                        self.writeback_carrier_writes(code, &written);
                        ran?.ok()
                    }
                    None => loan_env!(self, run_assigned_named_sub(&name, call_args))?.ok(),
                }
            }
            _ => {
                let call_args = Self::sub_call_args_from_value(Some(args));
                self.run_assigned_callable(callee.clone(), call_args, compiled_fns)?
                    .ok()
            }
        })
    }
}

/// Whether an argument is a value with no container to write to.
// Cost: O(1).
fn is_bare_value(arg: &Value) -> bool {
    !matches!(
        arg.view(),
        ValueView::ContainerRef(_)
            | ValueView::VarRef { .. }
            | ValueView::HashEntryRef { .. }
            | ValueView::Proxy { .. }
            | ValueView::Array(..)
            | ValueView::Hash(..)
            | ValueView::Pair(..)
    )
}

/// Whether calling `callable` means calling its `CALL-ME`: an object
/// instance, or a role mixin over one, that is no routine or method
/// object of its own.
// Cost: O(1).
fn calls_through_call_me(callable: &Value) -> bool {
    let inner = match callable.view() {
        ValueView::Mixin(inner, _) => inner.as_ref().clone(),
        _ => callable.clone(),
    };
    match inner.view() {
        ValueView::Instance { class_name, .. } => !crate::sym_in!(
            class_name,
            "Method" | "Submethod" | "Sub" | "Routine" | "Block" | "Code" | "WhateverCode"
        ),
        _ => false,
    }
}

/// The answer `RunAssignedCall` left for the assignment `name(args)`, and the
/// value to store.
// Cost: O(1).
pub(super) fn made_call(name: &str, args: &[Value]) -> Option<(AssignedCall, Value)> {
    use crate::lvalue_call_values::ValueLvalueCall;
    let (callee, held, value) = match crate::lvalue_call_values::classify_values(name, args)? {
        ValueLvalueCall::AssignMethod(call) => (call.method, call.method_args, call.value),
        ValueLvalueCall::AssignNamedSub(call) => (call.routine, call.call_args, call.last),
        _ => return None,
    };
    Some((AssignedCall::from_operands(callee, held)?, value.clone()))
}
