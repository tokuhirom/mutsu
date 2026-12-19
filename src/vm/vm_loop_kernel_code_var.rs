//! A loop kernel's call through a frame's own `&h` slot (`my &h = &g;
//! for ^$n { $s = h($_) }`): the kernel calls the sub kernel of the routine
//! the slot holds when the loop is entered, as it does for a direct `g($_)`
//! (#9912). A kernel runs no code that could rebind `&h`, and a region that
//! writes the slot does not type (`vm_loop_kernel_typing`), so the routine
//! read at entry is the one every iteration calls.

use super::*;

impl Interpreter {
    /// The entry of the sub kernel a `CallOnCodeVar` site of a loop kernel
    /// calls: the plain program-scope routine local `slot` holds
    /// (`code_var_target_is_plain_routine`), when it has a kernel for `arity`
    /// arguments. `None` (the loop declines) for anything else, or for a
    /// `|slip` or named argument.
    // Cost: O(1) probes, plus the callee's kernel compile the first time.
    pub(super) fn code_var_site_kernel(
        &mut self,
        code: &CompiledCode,
        slot: u32,
        arg_sources_idx: Option<u32>,
        arity: usize,
    ) -> Option<usize> {
        let kinds = crate::vm::vm_call_helpers::stack_arg_kinds(code, arg_sources_idx);
        if kinds.slip || kinds.named {
            return None;
        }
        let target = self.locals.get(slot as usize)?.clone().into_deref();
        if !self.code_var_target_is_plain_routine(&target) {
            return None;
        }
        let ValueView::Sub(data) = target.view() else {
            return None;
        };
        let cf = data.compiled_routine.as_ref()?;
        let kernel = self.kernel_for_call(cf, data.name, cf.package_sym(), arity, true)?;
        Some(kernel.entry)
    }
}
