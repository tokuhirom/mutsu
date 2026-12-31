//! `$x is raw` positional parameters on the positional-light call path
//! (ADR-23784).
//!
//! Such a parameter binds what a sigilless `\x` does, the argument's own
//! container or the bare value, so it shares the classification and the
//! promotion of `vm_call_light_sigilless.rs`. It differs in what the name is
//! afterwards: a `$` variable, whose refusal to be assigned lives in the
//! readonly-name set and not in a mark of the frame's env.

use super::vm_call_light_sigilless::LightSigillessBind;
use super::*;
use crate::ast::ParamDef;

/// Whether `pd` is a `$x is raw` whose shape the positional light call binds.
// Cost: O(t + len(tc)), t = traits, tc = the constraint's spelling.
pub(super) fn light_raw_param_ok(pd: &ParamDef) -> bool {
    pd.is_raw_scalar() && super::vm_method_container_params::method_container_param_ok(pd)
}

impl Interpreter {
    /// How `pd`, a `\x` or a `$x is raw`, binds `arg`, or `None` when the
    /// general binder has to do it.
    ///
    /// A parameter given an `@`/`%` variable is the aggregate itself: no
    /// Scalar to alias, so an element store, a `push` and an assignment to a
    /// `\x` (`SigillessAggregateStore`) all write into the one node both
    /// names hold. A `$` parameter given the topic's plain value keeps the
    /// general binder, which aliases the topic by name.
    // Cost: as `light_sigilless_bind`.
    pub(super) fn light_container_bind(
        &self,
        pd: &ParamDef,
        arg: &Value,
        caller_code: Option<&CompiledCode>,
        callee: &CompiledCode,
    ) -> Option<LightSigillessBind> {
        // Only a parameter: a capture (`|c`) keeps the variable.
        if self.is_native_variable_arg(arg) {
            return Some(LightSigillessBind::NativeValue);
        }
        if pd.sigilless && Self::is_aggregate_name_of_a_value(arg) {
            return Some(LightSigillessBind::NativeValue);
        }
        if let Some((name, value, index)) = arg.as_varref()
            && index.is_none()
            && name.as_str().starts_with(['@', '%'])
        {
            let in_cell = value.is_container_ref();
            return if pd.sigilless {
                super::vm_call_light_sigilless::is_untyped_aggregate(value)
            } else {
                !in_cell && Self::is_sigilless_assignable_aggregate(value)
            }
            .then_some(if in_cell {
                LightSigillessBind::NativeValue
            } else {
                LightSigillessBind::Readonly
            });
        }
        if pd.sigilless {
            return self.light_sigilless_bind(arg, caller_code, callee);
        }
        let bind = self.light_sigilless_bind(arg, caller_code, callee)?;
        match bind {
            LightSigillessBind::TopicValue => None,
            LightSigillessBind::Readonly | LightSigillessBind::NativeValue => Some(bind),
            // A container that holds an aggregate no Scalar wraps is
            // read-only by the general binder's rule.
            _ => {
                let held = arg.unwrap_varref().deref_container();
                (!Self::is_sigilless_assignable_aggregate(&held)).then_some(bind)
            }
        }
    }

    /// Record whether the `$x is raw` parameter `sym` may be assigned: only
    /// when it is bound to a container.
    // Cost: O(1).
    pub(super) fn mark_light_raw_param(&mut self, sym: Symbol, writable: bool) {
        self.unshadow_light_sigilless_alias(sym);
        if writable {
            self.lexicals.unmark_readonly_sym(sym);
        } else {
            self.lexicals
                .mark_readonly_sym_with(sym, crate::ast::ReadonlyKind::Immutable);
        }
    }
}
