//! Whether a routine's caller FETCHes a `Proxy` the routine returns.

use crate::compiled_lazy::RoutineBodySlot;
use super::Interpreter;
use crate::value::{RuntimeError, Value, ValueView};

impl Interpreter {
    /// [`crate::opcode::CompiledFunction::fetches_returned_proxy`] asked of a
    /// `FunctionDef`: whether its caller FETCHes a `Proxy` it returns. A
    /// routine that returns a container does not, and a 6.c routine's
    /// compiled body keeps it too (Proxy::Watched, #21684).
    // Cost: O(1) once the body is compiled; the first call compiles it.
    pub(crate) fn def_fetches_returned_proxy(def: &crate::ast::FunctionDef) -> bool {
        !Self::routine_is_rw_capable(def)
            && !def.routine_body().is_some_and(|body| body.get().keeps_returned_proxy)
    }

    /// The return type of the routine called on the left of an assignment,
    /// asked of the `Proxy` it answered: rakudo checks what its FETCH yields
    /// before the STORE. A routine that hands the `Proxy` of another one on
    /// makes no such check of the inner one there (`$page.resource-key($o) =
    /// 'x'`, whose FETCH makes up a key when there is none yet). Only a core
    /// type is asked: another name may mean nothing in the scope assigning.
    // Cost: O(1) for no `Proxy`; else one FETCH and one type check.
    pub(crate) fn check_assigned_proxy(
        &mut self,
        answer: &Value,
        spec: Option<&str>,
    ) -> Result<(), RuntimeError> {
        let Some(spec) = spec.filter(|_| answer.is_proxy_value()) else {
            return Ok(());
        };
        let name = spec.trim_end_matches(":D").trim_end_matches(":U");
        if crate::builtin_types::catalog::builtin_type_info(name).is_none() {
            return Ok(());
        }
        let was_lvalue = std::mem::replace(&mut self.in_lvalue_assignment, false);
        let checked = self.enforce_return_type_constraint(spec, answer.clone());
        self.in_lvalue_assignment = was_lvalue;
        checked.map(|_| ())
    }

    /// [`Self::check_assigned_proxy`] of the method `method` of `target`.
    // Cost: O(1) for no `Proxy`; else a method lookup besides.
    pub(crate) fn check_assigned_method_proxy(
        &mut self,
        answer: &Value,
        target: &Value,
        method: &str,
        args: &[Value],
    ) -> Result<(), RuntimeError> {
        let class_name = match target.view() {
            ValueView::Instance { class_name, .. } => class_name,
            ValueView::Package(name) => name,
            _ => return Ok(()),
        };
        if !answer.is_proxy_value() {
            return Ok(());
        }
        let def = self.resolve_method(class_name.as_str(), method, args, target)?;
        self.check_assigned_proxy(answer, def.and_then(|def| def.return_type).as_deref())
    }
}
