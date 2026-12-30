//! The method-call site inline cache (`vm_method_site_ic`) for a call on a
//! type object with a role mixed in (`(P but R).m`, and `self.m` in a method
//! called on one, #17228).
//!
//! In mutsu `P but R` is a `Mixin` around `P`'s type object, while Rakudo has
//! a class `P+{R}`. Every call walked the mixed-in roles, resolved the method
//! again and ran it in the general frame, about 45k instructions. The class is
//! there all the same: `but` composes it so that `.new` can build its
//! instances (`mixin_type_object_class`). A call answers as the class's own
//! type object does: the method is the class's, planned for its type object,
//! under the entry `(P but R).new.WHAT.m` would use at the same site. The
//! invocant stays the `Mixin` value.
//!
//! What a `Mixin` answers differently from that class keeps the full path:
//!
//! * a composition of more than one role (the class stacks the roles by
//!   name, the walk asks the newest first), or with a marker other than the
//!   runtime's own (`but True`, `but Enum::Value`);
//! * a method `.^add_method` put on the composition;
//! * a `proto method` whose own body runs, or a wrapped one;
//! * the names the mixin dispatch answers itself (`Str`, `clone`, `of`, ...);
//! * a plan with per-call conditions, whose refusal would hand the call to a
//!   lane for class receivers.

use super::vm_method_site_ic::MethodSiteIcAction;
use super::*;
use crate::runtime::proto_method_lookup::ProtoMethodCall;
use crate::value::MixinOverrides;

/// Whether `method` may be one a mixin answers before its roles and class.
// Cost: O(1).
fn mixin_answers_itself(method: Symbol) -> bool {
    crate::sym_in!(
        method,
        "Str" | "Stringy" | "gist" | "raku" | "clone" | "of" | "FALLBACK"
    )
}

/// Whether every per-call question of `plan` is settled by its key, so that a
/// replay never hands the call back.
// Cost: O(1).
fn plan_never_declines(plan: &super::vm_method_call_plan::MethodCallPlan) -> bool {
    plan.runs_lean()
        && !plan.private
        && !plan.per_call_args
        && !plan.container_params
        && !plan.named_slurpy
        && plan.array_slurpy.is_none()
        && plan.where_guard.is_none()
}

impl Interpreter {
    /// The class whose type object `inner but mixins` answers as, or `None`
    /// when it keeps the mixin dispatch (see the module docs).
    // Cost: O(1) once per composition and method generation; otherwise as
    // `mixin_type_object_class`.
    pub(super) fn mixin_type_object_class_of(
        &mut self,
        inner: &Value,
        mixins: &MixinOverrides,
    ) -> Option<Symbol> {
        let generation = self.types.registry().method_generation;
        if let Some(known) = mixins.type_object_class_memo(generation) {
            return known;
        }
        let one_plain_role = mixins
            .keys()
            .filter(|key| key.starts_with("__mutsu_role__"))
            .count()
            == 1
            && mixins.iter().all(|(key, value)| {
                key.starts_with("__mutsu_") && !matches!(value.view(), ValueView::Enum { .. })
            });
        let class = if one_plain_role {
            self.mixin_type_object_class(inner, mixins)
                .ok()
                .flatten()
                .map(|name| Symbol::intern(&name))
                .filter(|class| self.plain_method_lane_class_eligible(*class))
        } else {
            None
        };
        // Composing the class moves the generation.
        let generation = self.types.registry().method_generation;
        mixins.remember_type_object_class(generation, class);
        class
    }

    /// Answer the call of `method` at `code.ops[ip]` on a type object with a
    /// role mixed in from the type-object entry `key` of its site, deciding
    /// the entry first when there is none. `None`: the full path, with
    /// nothing changed.
    // Cost: a hit as `run_method_site_ic_plan`; deciding costs a method
    // resolution and `method_call_plan_for`, once per site, class and
    // registry generation.
    pub(super) fn try_mixin_type_object_site(
        &mut self,
        code: &CompiledCode,
        ip: usize,
        key: (usize, u32),
        method: Symbol,
        arity: usize,
    ) -> Option<Result<(), RuntimeError>> {
        if mixin_answers_itself(method) || !self.method_site_ic_gates_clear_for_replay() {
            return None;
        }
        let target_idx = self.stack.len().checked_sub(arity + 1)?;
        let class = {
            let receiver = self.stack[target_idx].clone();
            let ValueView::Mixin(inner, mixins) = receiver.view() else {
                return None;
            };
            if mixins.added_method(method.as_str()).is_some() {
                return None;
            }
            self.mixin_type_object_class_of(inner, mixins)?
        };
        let current = match self.method_site_ic_entry(key, class, method) {
            Some((action, write_generation))
                if self
                    .types
                    .method_site_ic_plan_current(class, method, write_generation) =>
            {
                Some(action)
            }
            _ => None,
        };
        let action = match current {
            Some(action) => action,
            None => {
                self.decide_mixin_type_object_site(class, method, target_idx)?;
                self.method_site_ic_entry(key, class, method)?.0
            }
        };
        let MethodSiteIcAction::Plan { arg_keys, plan } = action else {
            return None;
        };
        if !plan_never_declines(&plan) {
            return None;
        }
        let hit = self.run_method_site_ic_plan(code, ip, method, &arg_keys, &plan);
        if hit.is_some() {
            self.caches.method_site_ic_site = None;
        }
        hit
    }

    /// Resolve `class.method` for the arguments above `stack[target_idx]`,
    /// plan the call and record it for the armed site. `None` when a
    /// wrapper is on it or an argument has no type key.
    // Cost: O(m) for the resolution, m = MRO length, plus
    // `method_call_plan_for`.
    fn decide_mixin_type_object_site(
        &mut self,
        class: Symbol,
        method: Symbol,
        target_idx: usize,
    ) -> Option<()> {
        if self.types.method_wrapped_on(class, method) {
            return None;
        }
        // The full path runs a `proto method` body before any candidate.
        let runs_proto = self
            .lookup_proto_method(class.as_str(), method.as_str())
            .is_some_and(|(owner, proto)| {
                self.dispatcher_wrap_chain(class.as_str(), method.as_str())
                    .is_some()
                    || !matches!(
                        self.proto_method_call(class.as_str(), &owner, method.as_str(), &proto),
                        ProtoMethodCall::Transparent
                    )
            });
        let args = self.stack[target_idx + 1..].to_vec();
        if args
            .iter()
            .any(|a| a.is_varref() || a.needs_hllize_for_binding())
        {
            return None;
        }
        let mut arg_keys = Vec::with_capacity(args.len());
        if !args.is_empty() && !self.plain_lane_arg_keys_into(&args, &mut arg_keys) {
            return None;
        }
        let class_object = Value::package(class);
        let resolved = self
            .resolve_method_cached(
                class.as_str(),
                method.as_str(),
                class,
                method,
                &args,
                &class_object,
            )
            .ok()
            .flatten()
            .filter(|_| !runs_proto);
        let plan = resolved.and_then(|(owner, def)| {
            self.method_call_plan_for(method, owner, &def, &class_object, &args)
        });
        // (An accessor or a built-in method resolves to nothing here.)
        let action = match plan {
            Some(plan) if plan_never_declines(&plan) => MethodSiteIcAction::Plan {
                arg_keys: arg_keys.into(),
                plan,
            },
            _ => MethodSiteIcAction::Unplanned,
        };
        // The entry is this call's own: the arm stays for the full path.
        let saved = self.caches.method_site_ic_site;
        self.install_type_object_site_ic(class, method, args.len(), action);
        self.caches.method_site_ic_site = saved;
        Some(())
    }
}
