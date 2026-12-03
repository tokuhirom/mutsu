use super::vm_call_method_ops::MethodName;
use super::*;

impl Interpreter {
    /// Publish the binding a reflective method site actually addresses, before
    /// the call's rebound-receiver snapshot. A same-named slot is never a
    /// substitute for the receiver slot selected by the compiler.
    ///
    /// A slot the receiver's name only borrows -- a `given`/`for` topic slot
    /// (`__mutsu_given_topic`) addressed as `$_` -- is published for the call
    /// alone: the returned [`BorrowedPublication`] puts the enclosing `$_`
    /// back once the call returns ([`Self::unpublish_reflected_binding`]).
    /// Left in place, `.VAR` on the block's topic overwrote the outer topic
    /// (#20049).
    // Cost: O(1), an indexed local read and an env publication when needed.
    pub(super) fn publish_reflected_binding(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
        slot: Option<u32>,
    ) -> Option<BorrowedPublication> {
        let sym = code.const_sym(name_idx);
        let slot = slot? as usize;
        let binding = self.locals.get(slot).cloned()?;
        let previous = self.env().get_sym(sym).cloned();
        if previous
            .as_ref()
            .is_some_and(|old| old.same_binding(&binding))
        {
            return None;
        }
        self.env_mut().insert_sym(sym, binding);
        (code.local_sym(slot) != Some(sym)).then_some(BorrowedPublication { sym, previous })
    }

    /// Undo a [`Self::publish_reflected_binding`] of a borrowed slot.
    // Cost: O(1).
    pub(super) fn unpublish_reflected_binding(&mut self, publication: Option<BorrowedPublication>) {
        let Some(BorrowedPublication { sym, previous }) = publication else {
            return;
        };
        match previous {
            Some(value) => {
                self.env_mut().insert_sym(sym, value);
            }
            None => {
                self.env_mut().remove_sym(sym);
            }
        }
    }

    /// Resolve a dynamic method name before recording the named receiver's
    /// writeback boundary, so reflection observes the selected binding too.
    // Cost: O(a + n), a = arguments, n = receiver name length, plus the call.
    #[allow(clippy::too_many_arguments)]
    pub(super) fn exec_call_method_dynamic_mut_op(
        &mut self,
        code: &CompiledCode,
        ip: usize,
        arity: u32,
        target_name_idx: u32,
        target_slot: Option<u32>,
        modifier_idx: Option<u32>,
        quoted: bool,
        arg_sources_idx: Option<u32>,
    ) -> Result<(), RuntimeError> {
        self.sync_source_line(code, ip);
        let name = self
            .take_dynamic_method_name(arity as usize, quoted, "CallMethodDynamicMut")
            .inspect_err(|error| self.record_call_resume_point(code, ip, error))?;
        let publication = if arity == 0 && matches!(&name, Ok(method) if method == "VAR") {
            self.publish_reflected_binding(code, target_name_idx, target_slot)
        } else {
            None
        };
        let result = self.call_method_mut_site_around(
            code,
            ip,
            target_name_idx,
            target_slot,
            |vm| match name {
                Err(callable) => {
                    vm.accessor_ref_pending = false;
                    vm.exec_dynamic_callable_method(
                        code,
                        callable,
                        arity as usize,
                        modifier_idx,
                        arg_sources_idx,
                    )
                }
                Ok(method) => vm.exec_call_method_mut_named_op(
                    code,
                    MethodName::dynamic(&method),
                    arity,
                    target_name_idx,
                    target_slot,
                    modifier_idx,
                    arg_sources_idx,
                ),
            },
        );
        self.unpublish_reflected_binding(publication);
        result
    }
}

/// A receiver binding [`Interpreter::publish_reflected_binding`] put under a
/// name the slot only borrows, with the name's binding before it.
pub(super) struct BorrowedPublication {
    sym: crate::symbol::Symbol,
    previous: Option<Value>,
}
