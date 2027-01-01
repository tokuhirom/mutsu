//! The method calls of a light closure body (ADR-23784 step 5).
//!
//! `$s.chars` on an argument needs no frame when the site's memoized pure row
//! answers it (`vm_scalar_row_front`, `vm_list_row_front`). Every other method
//! call, and one whose site has no row for the argument (the first call, a
//! user class), runs through the general call path, which finds the
//! receiver's variable by name. For those the light call opens the env tier
//! a by-name routine call gets, over the closure's capture, with the
//! parameters in it.

use super::vm_method_site_lane::{pack, payload_matches};
use super::*;
use crate::builtins::method_table::{self, Receiver};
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

    /// Remember the pure rows of the body's method calls on the arguments
    /// `args`, for [`Self::light_method_rows_answer`] to find. A call fills its
    /// own site's memo, but a map or grep loop runs its own compiled copy of the
    /// block, so the sites of a closure only ever called by one would stay
    /// empty and every call of it would decline.
    // Cost: O(m), m = the body's method calls on parameters: O(1) each, plus a
    // table lookup and the memoized augment probe for a receiver type the site
    // does not remember.
    pub(super) fn note_light_method_rows(
        &mut self,
        code: &CompiledCode,
        shape: &LightClosureShape,
        args: &[Value],
    ) {
        if shape.needs_names || self.dispatch.native_base_bypass.is_some() {
            return;
        }
        let generation = self.types.registry_write_generation();
        let sites = code.constants.len();
        for &(slot, ip) in shape.param_method_sites.iter() {
            let ip = ip as usize;
            let Some(target) = shape.arg_of_slot(slot).and_then(|arg| args.get(arg)) else {
                return;
            };
            let Some(name_idx) = code
                .ops
                .get(ip)
                .and_then(super::vm_scalar_row_front::scalar_row_front_name)
            else {
                return;
            };
            if !(super::vm_scalar_row_front::is_inert_scalar_receiver(target)
                || target.is_array_view_value())
                || !crate::vm::vm_method_site_static::method_site_static_ok(code, ip)
            {
                return;
            }
            let Some(receiver) = Receiver::of(target) else {
                return;
            };
            let site = name_idx as usize;
            if code
                .method_sites
                .cached(sites, site, generation)
                .is_some_and(|payload| payload_matches(payload, receiver, 0))
            {
                continue;
            }
            let method_sym = code.const_sym(name_idx);
            let method = method_sym.as_str();
            if crate::vm::vm_call_method_mut_ops::scalar_early_lane_skips(method)
                || crate::vm::vm_call_method_mut_prenative::dispatch_branches_before_native_probe(
                    method,
                )
            {
                return;
            }
            let Some(row) = method_table::resolve(receiver, method_sym, 0)
                .filter(|&row| method_table::row(row).is_pure())
            else {
                return;
            };
            if self.native_lever_a_user_override_sym(target, method_sym) {
                return;
            }
            let payload = pack(receiver, 0, Some(row));
            code.method_sites.remember(sites, site, generation, payload);
        }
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
            // An `@`/`%`/`&` container answers for itself, and a `\x` has marks
            // of its own (`mark_light_terms`).
            if sym.with_str(|name| name.starts_with(['@', '%', '&', '\\'])) {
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
