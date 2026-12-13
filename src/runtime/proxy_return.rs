//! Whether a routine's caller FETCHes a `Proxy` the routine returns.

use super::Interpreter;

impl Interpreter {
    /// [`crate::opcode::CompiledFunction::fetches_returned_proxy`] asked of a
    /// `FunctionDef`: whether its caller FETCHes a `Proxy` it returns. A
    /// routine that returns a container does not, and a 6.c routine's
    /// compiled body keeps it too (Proxy::Watched, #21684).
    // Cost: O(1) once the body is compiled; the first call compiles it.
    pub(crate) fn def_fetches_returned_proxy(def: &crate::ast::FunctionDef) -> bool {
        !Self::routine_is_rw_capable(def)
            && !def.compiled.as_ref().is_some_and(|body| body.get().keeps_returned_proxy)
    }
}
