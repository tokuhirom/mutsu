//! `OpCode::MopMacro` (ADR-22082): the answer of a MOP macro (`.WHAT`,
//! `.HOW`, `.WHO`, `.WHERE`, `.VAR`, `.REPR`, `.DEFINITE`) from its operand
//! alone.
//!
//! The compiler emits the op for an identifier, modifier-free, argument-less
//! call, so no method is looked up: a user `method WHAT` is not called, a
//! `Junction` is not autothreaded and a wrap of the name does not intercept
//! it, as in Rakudo, where these are the `what`, `how`, `who`, `where`,
//! `p6var`, `p6reprname` and `p6definite` ops. Every other form of the call
//! (quoted, dynamic, qualified, hyper, `.^find_method`) is ordinary dispatch
//! and reaches `Mu`'s rows.

use super::*;
use crate::mop_macro::MopMacroKind;

impl Interpreter {
    /// The answer of the MOP macro `kind` for `operand`, as it lies on the
    /// stack. `.VAR` keeps a container operand (ADR-22082 D2); every other
    /// kind reads the value, so a `Proxy` is FETCHed first.
    // Cost: O(1) for the kind dispatch and the operand's tag tests, plus the
    // answer: `dispatch_what` / `dispatch_how` / `dispatch_who` for the type
    // questions, the identity hash for `.WHERE`, a FETCH for a `Proxy`.
    pub(super) fn exec_mop_macro(
        &mut self,
        code: &CompiledCode,
        kind: MopMacroKind,
        operand: Value,
    ) -> Result<Value, RuntimeError> {
        // A raw VM collection, a BOOT box or a `BOOT*` type object answers
        // its meta questions itself (`KnowHOW`, its `BOOT*` type).
        if crate::runtime::boot_collection::is_boot_collection_invocant(&operand)
            && let Some(answer) = Self::vm_collection_method(&operand, kind.name())
        {
            return answer;
        }
        if kind == MopMacroKind::Var {
            // A `Proxy`'s `.VAR` is the Proxy itself, decontainerized, so the
            // next method call does not FETCH. Any other operand is its own
            // container, or the value when it is none.
            if operand.is_proxy_value() {
                return Ok(Value::proxy_var_object(operand, String::new()));
            }
            return self.mop_var_of_container(operand);
        }
        let value = if operand.is_proxy_value() {
            loan_env!(self, auto_fetch_proxy(&operand))?
        } else {
            operand
        };
        match kind {
            MopMacroKind::What => self.dispatch_what(&value, Vec::new()),
            MopMacroKind::How => self.dispatch_how(&value, &[]),
            MopMacroKind::Who => match value.view() {
                ValueView::Package(name) if Self::is_pseudo_package_name(name.as_str()) => {
                    Ok(self.build_pseudo_stash(Some(code), &name.resolve()))
                }
                _ => self.dispatch_who(&value),
            },
            MopMacroKind::Where => {
                if let Some(address) = self.try_native_handle_repr_where(&value, "WHERE") {
                    return Ok(address);
                }
                crate::builtins::method_table::identity_where(&value, &[]).unwrap_or_else(|| {
                    Err(crate::runtime::did_you_mean::method_not_found(
                        "WHERE",
                        &crate::runtime::value_type_name(&value),
                    ))
                })
            }
            MopMacroKind::Repr => Ok(self.mu_repr_late(&value)),
            MopMacroKind::Definite => Ok(Value::truth(crate::runtime::value_is_definite(&value))),
            MopMacroKind::Var => unreachable!("answered above"),
        }
    }

    /// `.VAR` of an operand that is no `Proxy`: an element cell or an item
    /// container (`Scalar`) answers a `.VAR` view of itself, which reports `Scalar` and the
    /// container's own `.of`; a variable reference (an `is rw` routine's or
    /// accessor's returned container) asks the variable's descriptor
    /// (ADR-0064), and any other operand, an itemized aggregate included,
    /// is its own `.VAR`.
    // Cost: O(1), plus the descriptor lookup for a variable reference.
    fn mop_var_of_container(&mut self, operand: Value) -> Result<Value, RuntimeError> {
        if let Some((name, inner, _)) = operand.as_varref() {
            let (name, inner) = (name.resolve(), inner.clone());
            return self.call_method_mut_with_values(&name, inner, "VAR", Vec::new());
        }
        // A first-class element cell (an `is rw` routine's or accessor's
        // returned container): a view of the same cell, so a later `.WHAT`
        // tells the reflected cell from an aliased value.
        if let ValueView::ContainerRef(cell) = operand.view() {
            return Ok(Value::container_view(cell.clone()));
        }
        if let ValueView::Scalar(inner) = operand.view() {
            let cell = crate::gc::Gc::new(crate::value::ContainerCell::new(inner.clone()));
            return Ok(Value::container_view(cell));
        }
        Ok(operand)
    }
}
