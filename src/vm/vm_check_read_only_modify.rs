//! `OpCode::CheckReadOnlyModify`: the read-only check of a read-modify-write
//! target (`$x OP= v`, `$x .= meth`), #18986.
//!
//! It refuses exactly what `CheckReadOnly` refuses. Only the wording of one
//! refusal differs, as in rakudo: a name bound to an immutable value
//! (`my $x := "a"`) has no container, so modifying it reports the value,
//! "Cannot modify an immutable Str (a)", where a plain `$x = 1` says "Cannot
//! assign to an immutable value".

use super::vm_check_read_only::FreeVarBinding;
use super::*;
use crate::ast::ReadonlyKind;

impl Interpreter {
    // Cost: O(1), as `CheckReadOnly`; the error path is cold.
    #[inline]
    pub(crate) fn exec_check_read_only_modify_op(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
    ) -> Result<(), RuntimeError> {
        if self.read_only_check_clear(code, name_idx) {
            return Ok(());
        }
        self.exec_check_read_only_modify_gated(code, name_idx)
    }

    /// [`Self::exec_check_read_only_modify_op`] once the shared gates did not
    /// all clear.
    // Cost: O(1), as `CheckReadOnly`; the error path is cold.
    #[inline(never)]
    fn exec_check_read_only_modify_gated(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
    ) -> Result<(), RuntimeError> {
        self.exec_check_read_only_op_gated(code, name_idx)
            .map_err(|err| {
                self.immutable_binding_modify_error(code, name_idx)
                    .unwrap_or(err)
            })
    }

    /// The error a modification of `name_idx` raises when it is bound to an
    /// immutable value: X::Assignment::RO naming that value. `None` for every
    /// other refusal, which keeps its own wording.
    // Cost: O(d), d = env tiers walked to resolve a non-local name.
    fn immutable_binding_modify_error(
        &self,
        code: &CompiledCode,
        name_idx: u32,
    ) -> Option<RuntimeError> {
        let sym = code.const_sym(name_idx);
        let name = crate::vm::vm_value_helpers::const_str(code, name_idx);
        // `$_ += 1` on a bare topic is refused as `$_ = 1` is.
        if name == "_" {
            return match self.env().get(name)?.deref_container().view() {
                ValueView::Package(class) => Some(RuntimeError::assign_requires_concrete_object(
                    class.as_str(),
                )),
                _ => None,
            };
        }
        let slots = code.local_slots_of(sym);
        let decision = match slots {
            [] => self.free_var_nonlocal_decision(name, sym),
            [slot] => self.slot_rebind_decision(*slot),
            _ => None,
        };
        let (kind, value) = match decision {
            Some(FreeVarBinding::Readonly(kind, bound)) => (Some(kind), Some(bound)),
            _ => {
                let value = match slots {
                    [slot] => self.locals.get(*slot as usize).cloned(),
                    _ => self.env().get(name).cloned(),
                };
                (self.lexicals.readonly_kind_sym(sym), value)
            }
        };
        if !matches!(
            kind,
            Some(ReadonlyKind::Immutable | ReadonlyKind::ImmutableDeep | ReadonlyKind::TypeObject)
        ) {
            return None;
        }
        let value = value?.deref_container();
        if let (Some(ReadonlyKind::TypeObject), ValueView::Package(class)) = (kind, value.view()) {
            return Some(RuntimeError::assignment_ro_type_object(class.as_str()));
        }
        if value.is_nil() {
            return Some(RuntimeError::assignment_ro_nil());
        }
        crate::runtime::types::value_is_defined(&value)
            .then(|| RuntimeError::assignment_ro_value(value))
    }
}
