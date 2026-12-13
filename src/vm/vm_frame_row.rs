//! The VM's entry to the frame-bound built-ins (ADR-21132 D1, G1).

use super::*;

impl Interpreter {
    /// Answer a call through the frame path of a [`Handler::Frame`] row, with
    /// this op's frame (`code`) and the call's bind source; `None` when no
    /// frame row answers it, and the op goes on to its ordinary dispatch.
    ///
    /// [`Handler::Frame`]: crate::builtins::method_table::Handler::Frame
    // Cost: O(1) when no frame row has the name (a memo read); otherwise the
    // owner lookup and the handler's own cost.
    #[inline]
    pub(super) fn try_frame_row(
        &mut self,
        op: &'static str,
        code: &CompiledCode,
        bind_source: Option<&str>,
        method: Symbol,
        target: &Value,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        if !crate::builtins::method_table::names_a_frame_row(method) {
            return None;
        }
        let ctx = crate::builtins::method_table::CallFrameCtx { code, bind_source };
        let result =
            crate::builtins::method_table::invoke_frame(self, &ctx, method, target, args)?;
        crate::vm::vm_stats::record_dispatch_entry_intercept(op, "frame-row");
        Some(result)
    }
}
