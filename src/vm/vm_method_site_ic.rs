//! The method-call site inline cache (#18267, O2 call plan).
//!
//! A planned method call (`vm_method_call_plan`) or a generated-accessor read
//! (`vm_accessor_lane`) on an ordinary instance still walked a dozen layers
//! before reaching its memo: the site lanes, the lazy-named and `.VAR`
//! checks, the instance front, the accessor-lane probe, the plain-lane key
//! (one type-key intern per argument) and two hash probes. On `method-call`
//! that was ~3k instructions of a ~16k call.
//!
//! A site that has been answered by one of those memos records the answer
//! here, keyed by the site (`(chunk address, ip)`) and the receiver's class,
//! so a polymorphic site (`$shape.area` over circles, rectangles and
//! triangles) keeps one answer per class instead of overwriting a single
//! one on every class change. The next call at the site with a receiver of a
//! recorded class checks the registry generations and goes straight to the
//! memo's replay, in front of every layer.
//!
//! # Why an entry may answer for the site
//!
//! An entry is written only by the memo that just answered this call, and it
//! holds exactly what that memo is keyed on, so a hit replays what the memo
//! would have replayed:
//!
//! * **the call shape**: the op's method name and arity (re-read from the op
//!   at the hit), no modifier but `!` (`vm_method_site_ic_late`) or `?`
//!   (whose miss still answers `Nil` at the hit), not
//!   quoted, not `.VAR`/`throw`, and a receiver that is not an attribute
//!   aggregate slot;
//! * **the receiver's class** and, for a plan, **the arguments' type keys**
//!   (recomputed per hit and compared, as the plain-method lane does);
//! * **the registry**: the method generation (which clears the accessor and
//!   plain-method lanes) and the registry write generation (which clears the
//!   plan table) at install time; a hit requires both unchanged;
//! * **the process-wide gates** the skipped layers test on every call (an
//!   accessor-ref request, a wrap chain, `use fatal`) are re-tested on every
//!   hit. A class with a user `^find_method` gets no entry; declaring one
//!   moves the method generation.
//!
//! A chunk's address can be reused by another chunk after it is freed. That
//! cannot make an entry wrong: the entry is a function of the op shape, the
//! class, the argument keys and the generations, all re-checked against the
//! op actually at `ip`, never of which chunk installed it.
//!
//! The table lives in the per-interpreter `caches` subsystem, so it needs no
//! lock.

use super::*;

/// The most entries the site table holds before it starts over: a
/// megamorphic site adds one entry per receiver class, and the table must not
/// grow with the number of classes a program creates.
const METHOD_SITE_IC_CAPACITY: usize = 4096;

/// What a site answered the last time.
#[derive(Debug, Clone)]
pub(crate) enum MethodSiteIcAction {
    /// The generated accessor's plain read (`try_accessor_lane`), with the
    /// lane's `(layout id, entry)` once a hit has looked it up.
    Accessor(Option<(u32, u32)>),
    /// A planned user-method call (`run_method_call_plan`) for these argument
    /// type keys.
    Plan {
        arg_keys: std::sync::Arc<[Symbol]>,
        plan: std::sync::Arc<super::vm_method_call_plan::MethodCallPlan>,
    },
    /// A `CallMethod` site whose call was found unplannable: the full path
    /// runs, without deciding the plan again.
    Unplanned,
    /// A user method of a `Proxy` subclass called on its `.VAR` object
    /// (`vm_method_site_ic_proxy`).
    ProxyVar,
}

/// One site's recorded answer.
#[derive(Debug, Clone)]
pub(crate) struct MethodSiteIcEntry {
    pub(super) class: Symbol,
    pub(super) method: Symbol,
    pub(super) method_generation: u64,
    /// The `registry_type_generation` it was recorded under.
    pub(super) write_generation: u64,
    pub(super) action: MethodSiteIcAction,
}

/// A site entry a JIT arm may replay (`vm_jit_site_arm`): a planned call at
/// `ip` whose plan carries a method kernel, with what the entry is keyed on.
#[cfg(feature = "jit")]
#[derive(Debug, Clone)]
pub(crate) struct KernelSiteEntry {
    pub(crate) ip: u32,
    pub(crate) class: Symbol,
    pub(crate) method_generation: u64,
    pub(crate) write_generation: u64,
    pub(crate) arg_keys: std::sync::Arc<[Symbol]>,
    pub(crate) plan: std::sync::Arc<super::vm_method_call_plan::MethodCallPlan>,
}

/// The site the current method dispatch may record its answer for, with the
/// call shape its op had when it was armed.
#[derive(Debug, Clone, Copy)]
pub(crate) struct MethodSiteIcArm {
    pub(super) key: (usize, u32),
    pub(super) method: Symbol,
    pub(super) arity: usize,
    /// A `CallMethod` (not a `CallMethodMut`) site.
    pub(super) call_method: bool,
}

/// The key of the site at `code.ops[ip]`.
// Cost: O(1).
#[inline]
pub(super) fn site_key(code: &CompiledCode, ip: usize) -> (usize, u32) {
    (code as *const CompiledCode as usize, ip as u32)
}

/// Whether the method call at `ip` is an optional call (`.?name`).
// Cost: O(1).
fn site_is_optional_call(code: &CompiledCode, ip: usize) -> bool {
    let modifier_idx = match code.ops.get(ip) {
        Some(
            OpCode::CallMethodMut { modifier_idx, .. } | OpCode::CallMethod { modifier_idx, .. },
        ) => *modifier_idx,
        _ => None,
    };
    modifier_idx.is_some_and(|idx| code.const_sym(idx) == crate::sym!("?"))
}

/// The call shape a site must have for an entry to answer it: the method
/// name, the arity, and whether it is a `CallMethodMut`.
// Cost: O(1).
pub(super) fn site_shape(code: &CompiledCode, ip: usize) -> Option<(Symbol, usize, bool)> {
    match code.ops.get(ip)? {
        OpCode::CallMethodMut {
            name_idx,
            arity,
            target_slot,
            modifier_idx,
            quoted: false,
            ..
        } => {
            // An attribute receiver slot keeps its prologue/epilogue.
            if target_slot.is_some_and(|slot| code.local_attr_key(slot as usize).is_some()) {
                return None;
            }
            let method =
                super::vm_method_site_ic_late::site_method_sym(code, *name_idx, *modifier_idx)?;
            Some((method, *arity as usize, true))
        }
        OpCode::CallMethod {
            name_idx,
            arity,
            modifier_idx,
            quoted: false,
            ..
        } => Some((
            super::vm_method_site_ic_late::site_method_sym(code, *name_idx, *modifier_idx)?,
            *arity as usize,
            false,
        )),
        _ => None,
    }
}

/// A method name whose site never takes the cache: `.VAR` and the resumable
/// `throw` have site-level handling of their own.
// Cost: O(1).
pub(super) fn site_name_excluded(method: Symbol) -> bool {
    crate::sym_in!(method, "VAR" | "throw" | "rethrow" | "new")
}

impl Interpreter {
    /// The process-wide gates every skipped layer tests per call.
    ///
    /// The fatal gate reads the LEXICAL channel (#22988). Every Failure
    /// explosion check reads `lexical_fatal_mode` (`ModuleState` docs), and
    /// the full path resets it at each callee's entry; a lane that runs a
    /// callee body with no entry of its own stays off under `try` or
    /// `use fatal`. The dynamic `fatal_mode` only reaches a deferred
    /// `.map`/`.grep` Seq's capture, which a replayed body still builds
    /// through the same constructors, so a routine merely CALLED from a `try`
    /// keeps its caches.
    // Cost: O(1).
    #[inline]
    pub(super) fn method_site_ic_gates_clear(&self) -> bool {
        !self.module.lexical_fatal_mode && self.method_site_ic_gates_clear_for_replay()
    }

    /// [`Self::method_site_ic_gates_clear`] for a site entry whose call runs
    /// through [`Self::replay_method_call_plan`], which sets the callee's own
    /// `use fatal` state for the body, or reads an accessor: the caller's
    /// fatal scope does not reach either (#22988). A `try` body's own call
    /// keeps the cache; its result still meets the `FatalizeCallResult`
    /// that follows the call.
    // Cost: O(1).
    #[inline]
    pub(super) fn method_site_ic_gates_clear_for_replay(&self) -> bool {
        !self.accessor_ref().get()
    }

    /// [`Self::install_method_site_ic`] for the `CallMethod` site `key`,
    /// which this call arms itself (`vm_spec_call_resolve`).
    // Cost: as `install_method_site_ic`.
    pub(super) fn install_method_site_ic_at(
        &mut self,
        key: (usize, u32),
        (class, method, arity): (Symbol, Symbol, usize),
        action: MethodSiteIcAction,
    ) {
        let saved = self.caches.method_site_ic_site.replace(MethodSiteIcArm {
            key,
            method,
            arity,
            call_method: true,
        });
        self.install_method_site_ic(class, method, arity, action);
        self.caches.method_site_ic_site = saved;
    }

    /// Whether [`Self::install_method_site_ic`] records anything for a call of
    /// `method` with `arity` arguments now.
    // Cost: O(1).
    #[inline]
    pub(super) fn armed_site_keeps_entry(&self, method: Symbol, arity: usize) -> bool {
        self.caches
            .method_site_ic_site
            .as_ref()
            .is_some_and(|arm| arm.method == method && arm.arity == arity)
            && !site_name_excluded(method)
    }

    /// Record `action` for the armed site, if its op is a call of `method`
    /// with `arity` arguments (the receiver's class is `class`).
    ///
    /// An entry is a function of the op's call shape, the class, the argument
    /// keys and the registry generations only, so it is right for whichever
    /// site of that shape the arm names.
    // Cost: O(a) to clone the argument keys, a = arguments; once per site and
    // generation.
    pub(super) fn install_method_site_ic(
        &mut self,
        class: Symbol,
        method: Symbol,
        arity: usize,
        action: MethodSiteIcAction,
    ) {
        let keeps = self.armed_site_keeps_entry(method, arity);
        let Some(arm) = self.caches.method_site_ic_site.take().filter(|_| keeps) else {
            return;
        };
        let key = arm.key;
        if let MethodSiteIcAction::Plan { plan, .. } = &action
            && !plan.runs_lean()
        {
            // A plan off the lean frame may run a body that rebinds the
            // receiver's variable through `CALLER::`; the site's writeback
            // check stays on the full path for it. One that only its `*@x` or
            // its computed defaults keep off the frame passed the same tests
            // of the body.
            return;
        }
        if self.types.find_method_on(class) {
            return;
        }
        let method_generation = self.types.registry().method_generation;
        let write_generation = self.types.registry_type_generation();
        if self.caches.method_site_ic_generation != method_generation
            || self.caches.method_site_ic.len() >= METHOD_SITE_IC_CAPACITY
        {
            self.caches.method_site_ic_generation = method_generation;
            self.caches.method_site_ic.clear();
        }
        self.caches.method_site_ic.insert(
            (key.0, key.1, class),
            MethodSiteIcEntry {
                class,
                method,
                method_generation,
                write_generation,
                action,
            },
        );
    }

    /// Answer the call at `code.ops[ip]` from its site's entry, before every
    /// other layer. `None`: no entry applies, nothing was changed, and the
    /// caller runs its full path (having armed the site to record).
    // Cost: O(1) to refuse; a hit costs one hash probe, two generation reads
    // and, for a call with arguments, O(a) type keys, a = arguments.
    pub(super) fn try_method_site_ic(
        &mut self,
        code: &CompiledCode,
        ip: usize,
    ) -> Option<Result<(), RuntimeError>> {
        let key = site_key(code, ip);
        let Some((method, arity, mutating)) = site_shape(code, ip) else {
            self.caches.method_site_ic_site = None;
            return None;
        };
        self.caches.method_site_ic_site = Some(MethodSiteIcArm {
            key,
            method,
            arity,
            call_method: !mutating,
        });
        let target_idx = self.stack.len().checked_sub(arity + 1)?;
        // (A type object with a role mixed in decides its own entry.)
        if self.caches.method_site_ic.is_empty() && !self.stack[target_idx].is_mixin_value() {
            return None;
        }
        // Only an instance receiver (or a Proxy subclass's `.VAR` object,
        // `vm_method_site_ic_proxy`) can hit: refuse every other call before
        // hashing the site.
        // A `CallMethod` receiver that is an element container holding an
        // instance (`@a.tail.m`, `@a[0].m`) is decontainerized by the full
        // path before dispatch (`decont_itemized_instance_receiver`, the
        // `ContainerRef` arm of `exec_call_method_op_impl`): the hit sees the
        // instance, and a miss puts the container back.
        let mut held = None;
        if !self.stack[target_idx].is_instance_value() && !self.stack[target_idx].is_proxy_value() {
            // A type object (`vm_method_site_ic_type_object`). An optional
            // call keeps its miss rule on the full path.
            if !site_is_optional_call(code, ip)
                && let Some(result) = self.try_type_object_site_ic(code, ip, key, method, arity)
            {
                return Some(result);
            }
            if mutating {
                return None;
            }
            let inner = super::vm_method_site_ic_proxy::site_ic_contained_instance(
                &self.stack[target_idx],
                method,
            )?;
            held = Some(std::mem::replace(&mut self.stack[target_idx], inner));
        }
        // An optional call (`.?name`) keeps its miss rule on a hit: a
        // method-not-found for this receiver answers `Nil`, exactly as the
        // full path's `.?` arm does. Where the class has the method, that
        // arm is not reached either: the exception is the method's own.
        let optional_receiver =
            site_is_optional_call(code, ip).then(|| self.stack[target_idx].clone());
        let hit = self.method_site_ic_marked_hit(code, ip, key, (method, arity, mutating));
        if hit.is_some() {
            self.caches.method_site_ic_site = None;
        } else if let Some(container) = held {
            self.stack[target_idx] = container;
        }
        match (hit, optional_receiver) {
            (Some(Err(e)), Some(receiver))
                if self.optional_call_missed_receiver(&e, method.as_str(), &receiver)
                    && !receiver
                        .as_instance()
                        .map(|instance| instance.class_name)
                        .is_some_and(|class| self.class_answers_call(class, method)) =>
            {
                self.stack.push(Value::NIL);
                Some(Ok(()))
            }
            (hit, _) => hit,
        }
    }

    /// The `CallMethod` dispatch tail (`dispatch_compiled_method`) reached a
    /// compiled user method on an ordinary instance from an armed
    /// `CallMethod` site: every probe of that op's preamble declined it.
    /// Decide the call's plan here, as the `CallMethodMut` tail decides its
    /// own (`install_method_call_plan`), and record it for the site.
    // Cost: O(1) when no `CallMethod` site is armed; otherwise once per site
    // and generation, the plan decision, O(p * a), p = parameters, a =
    // arguments.
    pub(super) fn note_call_method_site_plan(
        &mut self,
        owner: Symbol,
        method: Symbol,
        def: &std::sync::Arc<crate::runtime::MethodDef>,
        target: &Value,
        args: &[Value],
    ) {
        if !self
            .caches
            .method_site_ic_site
            .is_some_and(|arm| arm.call_method && arm.method == method && arm.arity == args.len())
        {
            return;
        }
        let (class_name, type_object) = match target.as_instance() {
            Some(crate::value::InstancePeek { class_name, .. }) => (class_name, false),
            // A role punned in place is a class only while this call runs.
            None => match target.view() {
                ValueView::Package(name) if !self.types.is_role(name.as_str()) => (name, true),
                _ => return,
            },
        };
        if !self.plain_method_lane_class_eligible(class_name)
            || !self.method_site_ic_gates_clear_for_replay()
            || self.types.method_wrapped_on(class_name, method)
        {
            self.caches.method_site_ic_site = None;
            return;
        }
        let mut arg_keys = Vec::with_capacity(args.len());
        if !args.is_empty() && !self.plain_lane_arg_keys_into(args, &mut arg_keys) {
            self.caches.method_site_ic_site = None;
            return;
        }
        let action = match self.method_call_plan_for(method, owner, def, target, args) {
            Some(plan) if plan.runs_lean() => MethodSiteIcAction::Plan {
                arg_keys: arg_keys.into(),
                plan,
            },
            _ => MethodSiteIcAction::Unplanned,
        };
        if type_object {
            self.install_type_object_site_ic(class_name, method, args.len(), action);
        } else {
            self.install_method_site_ic(class_name, method, args.len(), action);
        }
    }

    pub(super) fn method_site_ic_hit(
        &mut self,
        code: &CompiledCode,
        ip: usize,
        key: (usize, u32),
        (method, arity, mutating): (Symbol, usize, bool),
    ) -> Option<Result<(), RuntimeError>> {
        let target_idx = self.stack.len().checked_sub(arity + 1)?;
        let (class_name, proxy) =
            super::vm_method_site_ic_proxy::site_ic_receiver_class(&self.stack[target_idx])?;
        let (action, write_generation) = self.method_site_ic_entry(key, class_name, method)?;
        match action {
            // Only for the `.VAR` object of a Proxy (`vm_method_site_ic_proxy`);
            // every other entry only for an instance.
            MethodSiteIcAction::ProxyVar if proxy && !mutating => {
                self.run_method_site_ic_proxy(code, ip, method, arity)
            }
            _ if proxy => None,
            MethodSiteIcAction::ProxyVar => None,
            MethodSiteIcAction::Accessor(slot) => {
                // The receiver is moved off the stack for the read (no count
                // changes) and put back if the lane declines; an answer
                // replaces it, as the call would. Only an arity-0 call reads
                // an accessor, so the receiver is the top of the stack.
                if arity != 0 {
                    return None;
                }
                let receiver = self.stack.pop()?;
                let Some(value) = self.method_site_ic_accessor_value(
                    code,
                    ip,
                    (key, class_name),
                    slot,
                    (method, arity),
                    &receiver,
                ) else {
                    self.stack.push(receiver);
                    return None;
                };
                drop(receiver);
                self.stack.push(value);
                self.method_site_ic_accessor_exit(mutating);
                Some(Ok(()))
            }
            MethodSiteIcAction::Unplanned => {
                // Nothing to replay, and nothing to decide again.
                self.caches.method_site_ic_site = None;
                None
            }
            MethodSiteIcAction::Plan { arg_keys, plan } => {
                if !self
                    .types
                    .method_site_ic_plan_current(class_name, method, write_generation)
                {
                    return None;
                }
                if self
                    .try_method_site_ic_kernel(code, ip, arity, &arg_keys, &plan)
                    .is_some()
                {
                    return Some(Ok(()));
                }
                self.run_method_site_ic_plan(code, ip, method, &arg_keys, &plan)
            }
        }
    }

    /// The plan replay of a site hit: the plain-method lane's per-call effects
    /// (`try_plain_method_early_lane`), then `run_method_call_plan`, inside
    /// the site's own frame of effects (`call_method_mut_site_around`).
    pub(super) fn run_method_site_ic_plan(
        &mut self,
        code: &CompiledCode,
        ip: usize,
        method: Symbol,
        arg_keys: &[Symbol],
        plan: &std::sync::Arc<super::vm_method_call_plan::MethodCallPlan>,
    ) -> Option<Result<(), RuntimeError>> {
        let (arity, arg_sources_idx, target_name) = match code.ops[ip] {
            OpCode::CallMethodMut {
                arity,
                arg_sources_idx,
                target_name_idx,
                ..
            } => (
                arity,
                arg_sources_idx,
                crate::vm::vm_value_helpers::const_str(code, target_name_idx),
            ),
            // A `CallMethod` receiver is a value, not a variable: no name to
            // arm a raw invocant from, as on its own dispatch tail.
            OpCode::CallMethod {
                arity,
                arg_sources_idx,
                ..
            } => (arity, arg_sources_idx, ""),
            _ => return None,
        };
        let arity = arity as usize;
        let target_idx = self.stack.len().checked_sub(arity + 1)?;
        let mut decoded = None;
        let mut args = Vec::new();
        if arity > 0 {
            if self.stack[target_idx + 1..]
                .iter()
                .any(|a| a.is_varref() || a.needs_hllize_for_binding())
            {
                return None;
            }
            args = self.stack.split_off(target_idx + 1);
            // A plain instance argument keys as exactly its class, and an
            // `Int`/`Num`/`Str`/`Bool` as exactly its type
            // (`multi_arg_type_keys_impl`: no container, `VarRef`, native or
            // definedness marker applies to one), so a call whose arguments
            // are all such values compares the types directly.
            let same = if arg_keys.len() == args.len()
                && args
                    .iter()
                    .zip(arg_keys)
                    .all(|(arg, key)| site_ic_simple_arg_key(arg) == Some(*key))
            {
                true
            } else {
                let mut keys = std::mem::take(&mut self.caches.plain_method_lane_scratch);
                keys.clear();
                let same = self.plain_lane_arg_keys_into(&args, &mut keys) && keys == arg_keys;
                keys.clear();
                self.caches.plain_method_lane_scratch = keys;
                same
            };
            if !same {
                self.stack.extend(args);
                return None;
            }
        } else if !arg_keys.is_empty() {
            return None;
        }
        // A `where` multi's plans hold under guards; none: the full path.
        let Some(plan) = Self::pick_method_call_plan(plan, &args) else {
            self.stack.extend(args);
            return None;
        };
        let plan = &plan;
        if arity > 0 {
            // A frame that reads no argument source (`arg_sources_unread`)
            // needs only the site's spread fact, not the per-call source list.
            let spread = if plan.arg_sources_unread {
                self.dispatch.call_arg_source_slots.clear();
                self.arg_sources_spread(code, arg_sources_idx)
            } else {
                decoded = self.decode_arg_sources_shared(code, arg_sources_idx);
                decoded.as_ref().is_some_and(|(_, spread)| *spread)
            };
            if spread {
                self.stack.extend(args);
                return None;
            }
        }
        self.sync_source_line(code, ip);
        let Some(target) = self.stack.pop() else {
            self.stack.extend(args);
            return None;
        };
        self.caches.ctor_lane_candidate = None;
        self.caches.plain_method_lane_candidate = None;
        if arity == 0 {
            self.dispatch.call_arg_source_slots.clear();
            self.dispatch.set_pending_call_arg_sources(None);
        } else {
            // No `reify_map_grep_seq_method_args`: the plan's argument keys
            // admit only scalar-kind values (`plan_arg_kind_ok`), never the
            // Seq or LazyList it reifies.
            self.dispatch
                .set_pending_call_arg_sources_shared(decoded.map(|(names, _)| names));
        }
        let result = self.in_method_call(|vm| {
            vm.run_method_call_plan(code, target_name, target, method, plan, args)
        });
        // The instance front's own exit bookkeeping.
        self.dispatch.set_pending_call_arg_sources(None);
        self.dispatch.call_arg_source_slots.clear();
        if let Err(e) = result {
            self.record_call_resume_point(code, ip, &e);
            return Some(Err(e));
        }
        self.apply_pending_rw_writeback(code);
        self.drain_pending_local_updates_after_call(code);
        Some(Ok(()))
    }
}

/// The key `multi_arg_type_keys_impl` gives an argument that is a plain
/// class instance (its class), an `Int`, `Num`, `Str` or `Bool` (the
/// well-known type symbol) or an untyped Array or List, with no marker
/// after it, read from the tag and the node header alone; `None` for anything else, which the full keying decides.
// Cost: O(1).
#[inline]
pub(super) fn site_ic_simple_arg_key(arg: &Value) -> Option<Symbol> {
    if let Some(class) = arg.plain_instance_class() {
        return Some(class);
    }
    // An untyped, uncomposed, unshaped Array or List (item or not)
    // keys as its type name and takes no marker.
    if let Some((data, kind)) = arg.as_array() {
        let plain = matches!(
            kind,
            ArrayKind::Array | ArrayKind::List | ArrayKind::ItemArray | ArrayKind::ItemList
        ) && !data.has_type_meta()
            && !data.composition.is_composed()
            && !arg.is_iteration_buffer_view()
            && !arg.needs_hllize_for_binding();
        return plain.then(|| {
            if kind.is_real_array() {
                crate::sym!("Array")
            } else {
                crate::sym!("List")
            }
        });
    }
    let wk = crate::type_id::well_known_types();
    match arg.view() {
        ValueView::Int(_) | ValueView::BigInt(_) => Some(wk.int.symbol()),
        ValueView::Num(_) => Some(wk.num.symbol()),
        ValueView::Str(_) => Some(wk.str_.symbol()),
        ValueView::Bool(_) => Some(wk.bool_.symbol()),
        _ => None,
    }
}
