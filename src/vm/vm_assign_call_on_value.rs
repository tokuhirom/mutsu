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
        let args = Self::sub_call_args_from_value(Some(&call_args));
        // A callee read through a container is invoked through what it holds,
        // as `CallOnValue` does.
        let callable = match callable.view() {
            ValueView::HashEntryRef { .. } => callable.hash_entry_read(),
            ValueView::ContainerRef(_) => callable.into_deref(),
            _ => callable,
        };
        let result = if calls_through_call_me(&callable) {
            self.lexicals.readonly_rw_tail = None;
            let result = self.vm_call_on_value(callable, args, Some(compiled_fns))?;
            self.lexicals.refuse_readonly_rw_tail(&result)?;
            self.assign_through_rw_result(result, value)?
        } else if let Some(sub) = callable.as_sub()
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
            self.assign_through_rw_result(result, value)?
        } else {
            self.assign_callable_lvalue_with_values(callable, args, value)?
        };
        self.stack.push(result);
        Ok(())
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
