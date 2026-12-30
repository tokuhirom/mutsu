//! The early form of the plain-method lane (`vm_call_method_plain_lane`):
//! a warm `(class, method, argument keys)` replayed in front of the
//! opcode-level receiver probes, not only after them.

use super::*;

impl Interpreter {
    /// The early form of the lane for a method call on an ordinary object
    /// or its class's type object: a hit skips the whole stretch of opcode-level receiver probes before the
    /// lane's own gate, not only the prefix after it (~2k of the ~15k
    /// instructions of `$o.m()`, ~3k of a one-argument call).
    ///
    /// The late gate sits after that stretch because several of its probes read
    /// the *instance* rather than the class. Hoisting the gate is sound only
    /// for a call none of them can claim, so this refuses by method name every
    /// probe in the stretch that reads per-instance state, and relies on the
    /// memo for the rest -- those key on the receiver's kind, the method name
    /// or the argument type keys, all fixed by the key (a `Seq`, a lazy list,
    /// a gather, a shaped array or a `Slip` is never an `Instance`):
    ///
    /// * `message`: the thrown-message attribute of an exception instance;
    /// * `value`: the weight pair of a QuantHash instance;
    /// * the renderers (`renders_receiver_elements`): the nested-`Proxy` scan
    ///   over the instance's attributes, and `raku`'s itemization test;
    /// * the push family: `vivify_bound_entry_variable` reads the variable's
    ///   binding by name;
    /// * `subbuf-rw`, `freeze`, `flat`, `Slip`: kind-specific interceptions.
    ///
    /// **A probe added to that stretch that reads the instance must add its
    /// method name here**, or a warm lane would skip it for the instances it
    /// would have claimed.
    ///
    /// The stretch also *transforms* the arguments before the late gate keys
    /// them. A call whose arguments it would change is refused, so the key
    /// computed here from the arguments as they stand is the late gate's key:
    /// a `VarRef`, a value `hllize_for_binding`
    /// rewrites, and the `AT-KEY` family (`coerce_assoc_key_arg` stringifies an
    /// object key through user code). The two non-probe effects it has on
    /// arguments that pass, like the spreading of a `|` argument before the
    /// key is made, are reproduced on a hit: the call's argument sources
    /// are published, and a deferred `.map`/`.grep` argument is reified.
    ///
    /// Also refused: any program with a user `^find_method` or a wrapped
    /// method (their probes sit in the stretch and are not covered by the
    /// memo's generation).
    // Cost: O(a), a = arguments (a type key each) -- one set probe.
    pub(super) fn try_plain_method_early_lane(
        &mut self,
        code: &CompiledCode,
        target_name: &str,
        name: super::vm_call_method_ops::MethodName<'_>,
        arity: usize,
        arg_sources_idx: Option<u32>,
    ) -> Option<Result<(), RuntimeError>> {
        let (method, method_sym) = (name.raw, name.sym);
        if self.caches.plain_method_lane.is_empty()
            || crate::vm::vm_call_method_plain_lane::early_lane_method_excluded(method)
            || (arity > 0
                && matches!(
                    method,
                    "AT-KEY" | "EXISTS-KEY" | "DELETE-KEY" | "ASSIGN-KEY" | "BIND-KEY"
                ))
        {
            return None;
        }
        let target_idx = self.stack.len().checked_sub(arity + 1)?;
        // A type object keys apart from an instance (`type_object_marker`,
        // as at the late gate); it has no state for a stretch probe to read.
        let (class_name, type_object) = match self.stack[target_idx].view() {
            ValueView::Instance { class_name, .. } => (class_name, false),
            ValueView::Package(name) => (name, true),
            _ => return None,
        };
        if self.types.find_method_on(class_name)
            || self.types.method_wrapped_on(class_name, method_sym)
        {
            return None;
        }
        // A call asked for a container (the right side of `:=`) keys apart
        // exactly as at the late gate (`plain_method_lane_key`), so a hit
        // replays the outcome recorded for such a call; the request is
        // consumed by the hit, as the full path consumes it.
        let want_ref = self.accessor_ref().get();
        if arity == 0 {
            self.refresh_method_caches_for_generation();
            let mut arg_keys = std::mem::take(&mut self.caches.plain_method_lane_scratch);
            arg_keys.clear();
            if want_ref {
                arg_keys.push(super::vm_method_call_plan::want_ref_marker());
            }
            if type_object {
                arg_keys.push(super::vm_method_call_plan::type_object_marker());
            }
            let key = (class_name, method_sym, arg_keys);
            let hit = self.caches.plain_method_lane.contains(&key);
            let plan = if hit {
                self.method_call_plan_for_hit(&key)
            } else {
                None
            };
            let mut arg_keys = key.2;
            if type_object
                && !want_ref
                && let Some(plan) = &plan
            {
                self.note_type_object_lane_plan((class_name, method_sym), &arg_keys, 0, plan);
            }
            arg_keys.clear();
            self.caches.plain_method_lane_scratch = arg_keys;
            if !hit {
                return None;
            }
            self.accessor_ref().set(false);
            let target = self.stack.pop()?;
            // What the stretch leaves behind for a call without arguments.
            self.caches.ctor_lane_candidate = None;
            self.caches.plain_method_lane_candidate = None;
            self.dispatch.call_arg_source_slots.clear();
            self.dispatch.set_pending_call_arg_sources(None);
            if let Some(plan) = plan {
                if !want_ref && let ValueView::Instance { class_name, .. } = target.view() {
                    self.install_method_site_ic(
                        class_name,
                        method_sym,
                        0,
                        super::vm_method_site_ic::MethodSiteIcAction::Plan {
                            arg_keys: std::sync::Arc::from([]),
                            plan: std::sync::Arc::clone(&plan),
                        },
                    );
                }
                return Some(self.run_method_call_plan(
                    code,
                    target_name,
                    target,
                    method_sym,
                    &plan,
                    Vec::new(),
                ));
            }
            return Some(self.run_plain_method_lane(
                code,
                target_name,
                target,
                method_sym,
                Vec::new(),
            ));
        }
        if self.stack[target_idx + 1..]
            .iter()
            .any(|a| matches!(a.view(), ValueView::VarRef { .. }) || a.needs_hllize_for_binding())
        {
            return None;
        }
        // The stretch's own decode: `true` means a `|` spread at the call site,
        // which it spreads before the late gate keys the arguments.
        let decoded = self.decode_arg_sources_shared(code, arg_sources_idx);
        let slips = decoded.as_ref().is_some_and(|(_, spread)| *spread);
        let args = self.stack.split_off(target_idx + 1);
        let (args, sources, unspread) = if slips {
            let (spread, sources) = super::vm_call_helpers::spread_call_args_by_syntax_shared(
                code,
                args.clone(),
                arg_sources_idx,
                decoded,
            );
            if spread.is_empty()
                || spread
                    .iter()
                    .any(|a| a.is_varref() || a.needs_hllize_for_binding())
            {
                self.stack.extend(args);
                return None;
            }
            (spread, sources, Some(args))
        } else {
            (args, decoded.map(|(names, _)| names), None)
        };
        self.refresh_method_caches_for_generation();
        let mut arg_keys = std::mem::take(&mut self.caches.plain_method_lane_scratch);
        let mut plan = None;
        let mut plan_head = None;
        let hit = self.plain_lane_arg_keys_into(&args, &mut arg_keys) && {
            if want_ref {
                arg_keys.push(super::vm_method_call_plan::want_ref_marker());
            }
            if type_object {
                arg_keys.push(super::vm_method_call_plan::type_object_marker());
            }
            let key = (class_name, method_sym, arg_keys);
            let hit = self.caches.plain_method_lane.contains(&key);
            if hit {
                plan = self.method_call_plan_for_hit(&key);
                // A `where` multi's plans hold under guards
                // (`vm_method_call_plan_where`): none holding takes the full
                // path, which plans the winner it reaches.
                plan_head = plan.clone();
                plan = self.pick_or_rearm_method_call_plan(plan, &key, &args);
            }
            arg_keys = key.2;
            // The site's inline cache reads the arguments as they lie on the
            // stack, a slip unspread.
            if type_object
                && !want_ref
                && unspread.is_none()
                && plan.is_some()
                && let Some(head) = &plan_head
            {
                self.note_type_object_lane_plan(
                    (class_name, method_sym),
                    &arg_keys,
                    args.len(),
                    head,
                );
            }
            hit
        };
        arg_keys.clear();
        self.caches.plain_method_lane_scratch = arg_keys;
        if !hit {
            self.stack.extend(unspread.unwrap_or(args));
            return None;
        }
        self.accessor_ref().set(false);
        let target = self.stack.pop()?;
        // What the stretch leaves behind for a call with these arguments.
        self.caches.ctor_lane_candidate = None;
        self.caches.plain_method_lane_candidate = None;
        self.dispatch.set_pending_call_arg_sources_shared(sources);
        if let Err(e) = self.reify_map_grep_seq_method_args(&target, method_sym, &args) {
            return Some(Err(e));
        }
        if let Some(plan) = plan {
            // The site's inline cache reads the arguments as they lie on the
            // stack, a slip unspread.
            if !want_ref
                && unspread.is_none()
                && let ValueView::Instance { class_name, .. } = target.view()
            {
                let mut arg_keys = Vec::with_capacity(args.len());
                if self.plain_lane_arg_keys_into(&args, &mut arg_keys) {
                    self.install_method_site_ic(
                        class_name,
                        method_sym,
                        args.len(),
                        super::vm_method_site_ic::MethodSiteIcAction::Plan {
                            arg_keys: arg_keys.into(),
                            plan: plan_head.unwrap_or_else(|| std::sync::Arc::clone(&plan)),
                        },
                    );
                }
            }
            return Some(self.run_method_call_plan(
                code,
                target_name,
                target,
                method_sym,
                &plan,
                args,
            ));
        }
        self.note_native_method_args(&name, args.len());
        Some(self.run_plain_method_lane(code, target_name, target, method_sym, args))
    }
}
