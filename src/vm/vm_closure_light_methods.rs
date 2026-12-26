//! The method calls of a light closure body (ADR-23784 step 5).
//!
//! `$s.chars` on an argument needs no frame when the site's memoized pure row
//! answers it (`vm_scalar_row_front`, `vm_list_row_front`). Every other method
//! call, and one whose site has no row for the argument (the first call, a
//! user class), runs through the general call path, which finds the
//! receiver's variable by name. For those the light call opens the env tier
//! a by-name routine call gets, over the closure's capture, with the
//! parameters in it.

use super::*;
use crate::light_closure_shape::LightClosureShape;

impl Interpreter {
    /// Whether the body's method calls all run through memoized pure rows on
    /// the arguments `args`, so that none needs the frame's env. True for a
    /// body without one.
    // Cost: O(m), m = the body's method calls on parameters; plus the
    // nested-Proxy scan of `list_row_front_row`.
    pub(super) fn light_method_rows_answer(
        &self,
        code: &CompiledCode,
        shape: &LightClosureShape,
        args: &[Value],
    ) -> bool {
        !shape.needs_names
            && shape.param_method_sites.iter().all(|&(slot, ip)| {
                let ip = ip as usize;
                shape.arg_of_slot(slot).is_some_and(|arg| {
                    let arg = &args[arg];
                    if arg.is_array_view_value() {
                        self.list_row_front_row(code, ip, arg).is_some()
                    } else {
                        self.scalar_row_front_row(code, ip, arg).is_some()
                    }
                })
            })
    }

    /// Whether a block whose topic is held in a slot may call its methods with
    /// the env tier: the topic is the argument's variable, so a method that
    /// may bind its invocant raw, or a read of the topic after a call that may
    /// have written that variable, needs the full call.
    // Cost: O(n), n = the body's ops.
    pub(super) fn topic_methods_stay_light(code: &CompiledCode, shape: &LightClosureShape) -> bool {
        use crate::runtime::raw_invocant::{
            native_method_boxes_lvalue_invocant, raw_invocant_method_possible_for,
        };
        !shape.topic_read_after_method
            && code.ops.iter().all(|op| match op {
                OpCode::CallMethodMut { name_idx, .. } => {
                    let name = code.const_sym(*name_idx);
                    !raw_invocant_method_possible_for(name)
                        && !name.with_str(native_method_boxes_lvalue_invocant)
                }
                _ => true,
            })
    }

    /// Put the bound parameters into the call's env tier `frame` under their
    /// names, as the full call binds them; a topic held in a slot is `$_`.
    // Cost: O(p), p = parameters.
    pub(super) fn name_light_params(
        &self,
        frame: &mut crate::env::Env,
        code: &CompiledCode,
        shape: &LightClosureShape,
    ) {
        for slot in 0..shape.params as usize {
            let sym = if shape.topic_param {
                Some(crate::symbol::wk::topic())
            } else {
                code.local_sym(slot)
            };
            if let Some(sym) = sym {
                let slot = slot + shape.first_param as usize;
                frame.insert_sym(sym, self.locals[slot].clone());
            }
        }
    }

    /// Mark the scalar parameters read-only in the call's readonly scope, as
    /// the full call's binder does: a closure the body makes records which of
    /// the variables it writes are read-only where it is made. The body's own
    /// writes need no mark, since a body that stores into a parameter has it
    /// in `written_params`.
    ///
    /// The slots are matched by name: the parts of a destructuring parameter
    /// have slots of their own.
    // Cost: O(p * d), p = parameter slots, d = parameters and parts declared.
    pub(super) fn mark_light_params_readonly(
        &mut self,
        data: &crate::value::SubData,
        code: &CompiledCode,
        shape: &LightClosureShape,
    ) {
        // A topic held in a slot is the argument's variable, not a new one.
        if shape.topic_param {
            return;
        }
        for slot in 0..shape.params as usize {
            let Some(sym) = code.local_sym(slot) else {
                continue;
            };
            // An `@`/`%`/`&` container answers for itself.
            if sym.with_str(|name| name.starts_with(['@', '%', '&'])) {
                continue;
            }
            let declared = data
                .param_defs
                .iter()
                .flat_map(|pd| {
                    std::iter::once(pd).chain(pd.sub_signature.as_deref().unwrap_or_default())
                })
                .find(|pd| sym.with_str(|name| name == pd.name));
            let kind = match declared {
                // `is copy` and `is rw` are writable, and a sigilless name
                // is bound to what it was given.
                Some(pd) if pd.has_traits() || pd.sigilless => continue,
                Some(pd) => {
                    let mode = crate::vm::vm_scalar_param_bind::scalar_param_bind(pd);
                    crate::vm::vm_scalar_param_bind::readonly_kind_for_bind(
                        self.resolve_param_bind(mode, pd),
                    )
                }
                None => crate::ast::ReadonlyKind::Alias,
            };
            self.lexicals.mark_readonly_sym_with(sym, kind);
        }
    }
}
