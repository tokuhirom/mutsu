//! The method-call plan (ADR-15737 D1): a plain-method-lane hit that replays
//! the call's resolution and binding decision instead of recomputing them.
//!
//! A lane hit (`vm_call_method_plain_lane`) already skips the opcode-level
//! probe stretch, but it then still walks the whole dispatch tail on every
//! call: `try_compiled_method_mut_or_interpret_sym` and
//! `compiled_mut_resolved_dispatch` re-ask the class-scoped-accessor and
//! accessor-wins probes, resolve the method, look for a wrap chain, and
//! `call_compiled_method_in_unit` re-runs the fast-path gate
//! ([`Interpreter::method_fast_gate`]) over the whole signature -- about a
//! quarter of a plain method call, none of it depending on anything but the
//! receiver's class, the method and the argument types.
//!
//! A [`MethodCallPlan`] records the outcome of that tail once per lane key:
//! the resolved `(owner, MethodDef)` and the gate's verdict. A lane hit that
//! finds a plan goes straight to the fast binder
//! (`call_compiled_method_fast`), running only the tail's per-call effects
//! (the raw-invocant arrival channel, the method-dispatch frame, the
//! attribute commit and the Proxy fetch on return).
//!
//! # Why a replayed decision is the decision the tail would make
//!
//! * **Resolution** is a function of the registry for a non-`multi` method
//!   (`resolve_method_cached` serves it from a `(class, method)` memo). A
//!   `multi` winner can depend on argument values (a `where` candidate), so a
//!   multi is planned only when no candidate of its family can
//!   (`multi_dispatch_type_cacheable`): its winner is then a function of the
//!   argument type keys, which the lane key holds (ADR-15737 D1b).
//! * **The accessor and wrap probes** (`winning_class_scoped_accessor`,
//!   `resolve_user_method_or_accessor_sym`, `check_method_wrap_chain`) read
//!   the registry only.
//! * **The gate** reads the signature, the compiled code, the argument list,
//!   the call site's argument sources, the receiver and its attribute cell. A
//!   plan is installed only where the gate's reading is fixed by the argument
//!   type keys: no parameter that may alias the caller's container (sigilless,
//!   `is rw`, `is raw`, a `does` target, which bind by whether the argument
//!   came from a variable); no `Seq` argument, no `Array`/`Hash` named
//!   argument value, and no typed, shaped or object-hash `Array`/`Hash`
//!   argument (whose container sharing also depends on the argument sources;
//!   an untyped one binds the container itself whatever its source); no
//!   container but a plain shared cell holding a scalar-like
//!   value, whose position the lane key marks
//!   ([`Interpreter::plain_lane_arg_keys_into`]) so a plan decided for a cell
//!   never answers for a plain value. A named argument with a scalar value is
//!   keyed by its name and its value's type. The receiver must be an
//!   ordinary instance (a user class's, or a runtime mixin type's the lane
//!   admits: `plain_method_lane_mixin_eligible`), or such a class's type object
//!   (`vm_method_call_plan_type_object`), which has no attribute cell and
//!   whose lane key carries `type_object_marker`.
//! * **Both gates replay it**: the early lane, and the late gate a call the
//!   early lane refuses reaches (a `VarRef` argument, a `|` spread), whose
//!   arguments are exactly the tail's.
//!
//! The whole plan table is keyed on the registry *write* generation, which
//! every registry write moves (`registry_mut`), so no plan outlives a
//! declaration, an `augment`, a wrap or a role composition. The table lives
//! in the per-interpreter `caches` subsystem, so it needs no lock (ADR-15737,
//! *Threads*).

use super::*;

/// The replayable outcome of one lane key's dispatch tail.
#[derive(Debug)]
pub(crate) struct MethodCallPlan {
    /// The class that declares the resolved method.
    pub(crate) owner: Symbol,
    /// The resolved (non-`multi`, compiled) method.
    pub(crate) def: std::sync::Arc<crate::runtime::MethodDef>,
    /// The fast-path gate's `can_skip_merge` for this key.
    pub(crate) can_skip_merge: bool,
    /// The method needs none of the general binder's optional machinery
    /// and runs in the lean frame (`vm_method_lean_frame`).
    pub(crate) lean: bool,
    /// The lean frame may run as a slot frame (ADR-18393 stage 1,
    /// `vm_method_slot_frame`): decided once per plan from the body's ops.
    pub(crate) slot_frame: bool,
    /// The type name a slot frame's return-spec check needs held to the
    /// global type on each call (`vm_method_slot_frame::slot_return_guard_ok`);
    /// `None` for a method with no return spec.
    pub(crate) slot_return_guard: Option<Symbol>,
    /// The slot body declares a `my`, so its slot frame keeps a full
    /// call-frame record and an overlay (`vm_method_slot_frame::slot_body_declares`).
    pub(crate) slot_overlay: bool,
    /// The slot body passes a parameter on, so its slot frame keeps a full
    /// call-frame record and marks the parameters readonly
    /// (`vm_method_slot_frame::slot_body_passes_params`).
    pub(crate) slot_marks_params: bool,
    /// `attr_default_classes` for the owner and receiver class: whether the
    /// lean and slot frames register attribute defaults on entry
    /// (`vm_method_attr_defaults`).
    pub(crate) attr_defaults: (bool, bool),
    /// A parameter may alias the caller's container (sigilless, `is raw`,
    /// `is rw`): whether this call binds it on the fast binder depends on
    /// where each argument came from, so a replay re-checks the argument
    /// sources (`method_container_args_light`) and promotes the caller's
    /// variables to shared cells (`promote_method_container_args`), exactly
    /// as the dispatch tail would.
    pub(crate) container_params: bool,
    /// A private method (`$obj!name`): whether the calling context may
    /// dispatch it depends on the caller, not on the lane key, so a replay
    /// re-asks `can_fast_dispatch_private_method_vm` on every call, as the
    /// private dispatch arm does.
    pub(crate) private: bool,
    /// The method has a `*%h` the fast binder fills
    /// (`method_has_light_named_slurpy`): a replay checks and promotes the
    /// call's leftover named arguments. A function of the `MethodDef` alone,
    /// so it is answered once here rather than by a parameter scan per call.
    pub(crate) named_slurpy: bool,
    /// For a method with a `*@x` the fast binder fills
    /// (`MethodDef::has_light_array_slurpy`), its ordinary positional parameter
    /// count: a replay checks the arguments past those.
    pub(crate) array_slurpy: Option<usize>,
    /// Only its `*@x` keeps the plan off the lean frame, which takes a call
    /// once its arguments are packed (`pack_method_slurpy`); the callee looks
    /// at nothing of its caller, so a compiled body may make the call
    /// (`spec_call`).
    pub(crate) lean_but_slurpy: bool,
    /// Only parameters whose omitted value is computed, or a body that
    /// redispatches (`callsame`), keep the plan off the lean frame, which
    /// runs those defaults in its prologue (`LeanShapes::DefaultedMethod`).
    /// Or the body names a role binding (`installs_role_bindings`).
    /// No kernel, slot frame or compiled body takes such a call: they have no
    /// prologue, and may run without the call's deferral frame.
    pub(crate) lean_but_defaults: bool,
    /// The body names one of the method's role composition bindings (`T`), so
    /// the lean frame installs them. Only a [`Self::lean_but_defaults`] plan.
    pub(crate) installs_role_bindings: bool,
    /// Every user-typed positional parameter names the class it spells
    /// (`vm_method_user_named::spelled_user_type`).
    pub(crate) spelled_types: bool,
    /// The lean frame binds every parameter without reading where its
    /// argument came from (`lean_reads_no_arg_sources`): the site skips
    /// building the per-call argument-source list.
    pub(crate) arg_sources_unread: bool,
    /// The body a slot frame runs, when `slot_frame` is set
    /// (`vm_method_slot_frame::slot_frame_body_code`): built once with the
    /// plan, so the per-call path makes no decision about it.
    pub(crate) slot_body: Option<std::sync::Arc<CompiledCode>>,
    /// The type words a slot body reads, replayed once recorded
    /// (`vm_method_slot_replay`); `slot_body` is `None` when this is set.
    pub(crate) slot_replay: Option<super::vm_method_slot_replay::SlotReplay>,
    /// The method's local slot names as one atomic-name mask, for the slot
    /// frame's per-call entry check (`slot_frame_entry_ok`): built once, so a
    /// process with an atomic variable somewhere asks only about these names.
    pub(crate) slot_atomic_names: crate::local_read_names::NameMask,
    /// The method kernel of a slot-frame body that is closed arithmetic
    /// (`vm_method_kernel`), tried before the slot frame, or of a lean body
    /// that ends in a construction (`vm_method_kernel_ctor`).
    pub(crate) kernel: Option<super::vm_method_kernel::MethodKernel>,
    /// The body `kernel` was compiled from and runs against: the slot body,
    /// or the method's own compiled code for a construction kernel (whose
    /// bareword and construction-site memos the lean frame fills).
    pub(crate) kernel_body: Option<std::sync::Arc<CompiledCode>>,
    /// What the fast binder's prologue asks of the owner and the method on
    /// every call, answered once for this plan (#18267 D1a); `None` when the
    /// answer can change without a registry write (a published mixin owner).
    pub(crate) facts: Option<MethodFrameFacts>,
    /// For a winner of a `where` multi (`vm_method_call_plan_where`): the
    /// `where` outcomes the plan holds under, and the plan recorded before it
    /// for the same key, tried next when these do not hold.
    pub(crate) where_guard: Option<super::vm_method_call_plan_where::GuardedLink>,
    /// What the omitted optional positional parameters bind, appended to the
    /// arguments before a kernel, a lean or a slot frame reads them. Empty for
    /// a plan that is not lean.
    pub(crate) fills: Box<[Value]>,
    /// The plan has work on every call: it has `fills` to append, or a
    /// parameter is a subset, whose check reads each argument's value. A lane
    /// that decides once for every argument of a kind (a loop or JIT arm, a
    /// specialized body) refuses it, as it does a guarded plan.
    pub(crate) per_call_args: bool,
    /// The specializing tier's compiled body (ADR-22739 S2,
    /// `vm_spec_body`), compiled once the method's feedback has settled.
    pub(crate) spec: super::vm_spec_body::SpecCell,
}

/// The per-call questions `call_compiled_method_fast_in_unit` asks that are
/// a function of the resolved `(owner, MethodDef)` and the receiver class
/// alone, so a [`MethodCallPlan`] answers them once (#18267 D1a). Each reads
/// the registry only, which the plan table's generation key pins.
#[derive(Debug, Clone, Copy)]
pub(crate) struct MethodFrameFacts {
    /// `is_role(owner)`.
    pub(crate) owner_is_role: bool,
    /// `method_has_role_bindings(def, owner, receiver)`.
    pub(crate) has_role_bindings: bool,
    /// `method_body_package(owner, owner_sym, def)`.
    pub(crate) body_package: Option<Symbol>,
    /// The role the body was written in (`?ROLE`), interned.
    pub(crate) role_context: Option<Symbol>,
}

impl MethodFrameFacts {
    /// The role a method body runs for: its owner when the owner is a role,
    /// else the role it was composed from, if any.
    // Cost: O(1) plus one intern for a composed role method.
    pub(crate) fn role_context_of(
        owner_is_role: bool,
        owner_sym: Symbol,
        def: &crate::runtime::MethodDef,
    ) -> Option<Symbol> {
        if owner_is_role {
            Some(owner_sym)
        } else {
            def.original_role
                .as_deref()
                .or(def.role_origin.as_deref())
                .map(Symbol::intern)
        }
    }
}

/// How `call_compiled_method_fast` runs a call: the fast-path gate's
/// `can_skip_merge`, and a plan's precomputed [`MethodFrameFacts`].
#[derive(Debug, Clone, Copy)]
pub(crate) struct MethodFastHints {
    pub(crate) can_skip_merge: bool,
    pub(crate) facts: Option<MethodFrameFacts>,
    /// The dispatch already ran this winner's `where` clauses and subset
    /// predicates against the arguments (a multi winner, #10986): the fast
    /// binder trusts that verdict.
    pub(crate) skip_constraint_recheck: bool,
}

impl MethodFastHints {
    /// A call that was not replayed from a plan: every fact is asked anew.
    // Cost: O(1).
    pub(crate) fn unplanned(can_skip_merge: bool) -> Self {
        MethodFastHints {
            can_skip_merge,
            facts: None,
            skip_constraint_recheck: false,
        }
    }

    /// These hints, with the dispatch's verdict on the winner's constraint
    /// predicates ([`Self::skip_constraint_recheck`]).
    // Cost: O(1).
    pub(crate) fn trusting(self, skip_constraint_recheck: bool) -> Self {
        MethodFastHints {
            skip_constraint_recheck,
            ..self
        }
    }
}

use super::vm_method_plan_arg_kinds::plan_arg_kind_ok;
pub(super) use super::vm_method_plan_arg_kinds::{type_object_marker, want_ref_marker};

impl Interpreter {
    /// The plan table entry for `key`: `Some(Some(plan))` to replay,
    /// `Some(None)` when this key was found unplannable under the current
    /// registry, `None` when nothing has been decided yet.
    // Cost: O(a) to hash the key, a = argument type keys.
    pub(super) fn method_call_plan_lookup(
        &mut self,
        key: &crate::runtime::PlainMethodLaneKey,
    ) -> Option<Option<std::sync::Arc<MethodCallPlan>>> {
        let generation = self.types.registry_write_generation();
        if self.caches.method_call_plans_generation != generation {
            self.caches.method_call_plans_generation = generation;
            self.caches.method_call_plans.clear();
            return None;
        }
        self.caches.method_call_plans.get(key).cloned()
    }

    /// The plan to replay for a lane hit on `key`; when none has been decided
    /// under the current registry, asks the tail this hit is about to run to
    /// decide it.
    // Cost: O(a) to hash the key, a = argument type keys; plus a key clone
    // once per key and registry generation.
    pub(super) fn method_call_plan_for_hit(
        &mut self,
        key: &crate::runtime::PlainMethodLaneKey,
    ) -> Option<std::sync::Arc<MethodCallPlan>> {
        match self.method_call_plan_lookup(key) {
            Some(plan) => plan,
            None => {
                self.caches.want_method_call_plan(key);
                None
            }
        }
    }

    /// Record the plan (or that there is none) for the dispatch tail that just
    /// resolved `class_sym.method_sym` to `(owner, def)`, when a lane gate
    /// asked for one for exactly this call (the candidate's class, method and
    /// argument type keys must all be this call's).
    ///
    /// Runs before the method body, so nothing the body dispatches can
    /// consume or replace the candidate first.
    // Cost: O(p * a) once per key and registry generation (the gate), p =
    // parameters, a = arguments; O(1) when no candidate is pending.
    pub(super) fn install_method_call_plan(
        &mut self,
        class_sym: Symbol,
        method_sym: Symbol,
        owner: Symbol,
        def: &std::sync::Arc<crate::runtime::MethodDef>,
        target: &Value,
        args: &[Value],
    ) {
        let Some(key) = self
            .caches
            .method_call_plan_candidate
            .take_if(|key| key.0 == class_sym && key.1 == method_sym)
        else {
            return;
        };
        let mut arg_keys = Vec::with_capacity(args.len());
        if !args.is_empty() && !self.plain_lane_arg_keys_into(args, &mut arg_keys) {
            return;
        }
        // The container-request and type-object markers are the gate's, not
        // the arguments'.
        if key.2.contains(&want_ref_marker()) {
            arg_keys.push(want_ref_marker());
        }
        if target.is_package_value() {
            arg_keys.push(type_object_marker());
        }
        if arg_keys != key.2 {
            return;
        }
        let plan =
            self.method_call_plan_of_resolved((class_sym, method_sym), owner, def, target, args);
        let Some(plan) = self.chain_guarded_plan(&key, plan) else {
            return;
        };
        self.store_method_call_plan(key, plan);
    }

    /// The plan for a call of `class_sym.method_sym` the dispatch resolved to
    /// `(owner, def)`, or `None` when its winner depends on more than a plan's
    /// key holds or its shape is one a replay may not skip.
    // Cost: as `method_call_plan_for`, plus O(c) for a multi, c = candidates.
    pub(super) fn method_call_plan_of_resolved(
        &mut self,
        (class_sym, method_sym): (Symbol, Symbol),
        owner: Symbol,
        def: &std::sync::Arc<crate::runtime::MethodDef>,
        target: &Value,
        args: &[Value],
    ) -> Option<std::sync::Arc<MethodCallPlan>> {
        // A private method is not inherited: an unqualified `self!m` names
        // the calling class's own `!m` (#18831), so with two `!m`s in the
        // receiver's MRO the winner depends on the caller, which the lane key
        // does not hold.
        let caller_dependent = method_sym
            .as_str()
            .strip_prefix('!')
            .is_some_and(|private| {
                self.types
                    .private_method_declarers(class_sym.as_str(), private)
                    > 1
            });
        // The lanes read a plan's key before the call site's argument sources
        // are at hand, and only its source tells a `my int $i` from a boxed
        // `Int`: a multi with a native candidate resolves on every call, unless
        // these argument types fit one candidate only.
        let source_dependent = def.is_multi
            && self
                .method_candidate_shape_split(class_sym.as_str(), method_sym.as_str())
                .multi_native
            && !self.one_candidate_admits(class_sym.as_str(), method_sym.as_str(), args);
        if caller_dependent || source_dependent {
            None
        } else {
            self.method_call_plan_for(method_sym, owner, def, target, args)
        }
    }

    /// Record `plan` (or that there is none) for `key` under the current
    /// registry generation.
    // Cost: O(a) to hash the key, a = argument type keys.
    pub(super) fn store_method_call_plan(
        &mut self,
        key: crate::runtime::PlainMethodLaneKey,
        plan: Option<std::sync::Arc<MethodCallPlan>>,
    ) {
        let generation = self.types.registry_write_generation();
        if self.caches.method_call_plans_generation != generation {
            self.caches.method_call_plans_generation = generation;
            self.caches.method_call_plans.clear();
        }
        // The kernels replay a plan they find with no question of their own.
        let plan = plan.filter(|_| !self.types.find_method_on(key.0));
        self.caches.method_call_plans.insert(key, plan);
    }

    /// The plan for this resolved call, or `None` when its shape is outside
    /// what a replay may skip (see the module docs).
    // Cost: O(p * a), p = parameters, a = arguments.
    pub(super) fn method_call_plan_for(
        &mut self,
        method_sym: Symbol,
        owner: Symbol,
        def: &std::sync::Arc<crate::runtime::MethodDef>,
        target: &Value,
        args: &[Value],
    ) -> Option<std::sync::Arc<MethodCallPlan>> {
        let attributes = match target.view() {
            ValueView::Instance { attributes, .. } => Some(attributes.clone()),
            ValueView::Package(_) => None,
            _ => return None,
        };
        // The entry of the tail's prefix that a hit skips and that is not a
        // probe: a native array's retyped answer and `.new` on a built-in
        // instance. A private call is planned by its own dispatch arm
        // (`try_private_compiled_mut_dispatch`); its multi resolution reads
        // the arguments by a path of its own, so a private multi is not.
        let method = method_sym.as_str();
        let private = method.starts_with('!');
        // A multi is planned only when its family's winner is a function of the
        // argument type keys the lane key holds (no `where`, literal, subset,
        // smiley or `is rw` candidate; `multi_dispatch_type_cacheable`), which
        // is also the condition under which the dispatch tail memoizes its
        // resolution (ADR-15737 D1b).
        // A Proxy argument's lane key does not change with what it holds (a
        // FETCH may answer a different type on every call), so the winner
        // would not be a function of the key. A plain shared cell keys by its
        // contents (`multi_arg_type_keys_impl`) behind its position marker,
        // and every replay re-keys it, so its winner is.
        // A multi whose winner also depends on `where` clauses is planned
        // under the guard of the outcomes that chose it
        // (`vm_method_call_plan_where`).
        let mut where_guard = None;
        let multi_unplannable = def.is_multi
            && (args
                .iter()
                .any(|a| super::vm_call_helpers::bound_proxy(a).is_some())
                || match target.view() {
                    ValueView::Instance { class_name, .. } => {
                        !self.multi_dispatch_type_cacheable(
                            class_name,
                            method_sym,
                            class_name.as_str(),
                            method,
                        ) && {
                            where_guard =
                                self.method_where_guard(class_name, method_sym, def, target, args);
                            where_guard.is_none()
                        }
                    }
                    // A type object resolves its multi as an instance of the
                    // class does; its plans key apart (`type_object_marker`).
                    // A `where` family is left to the full path.
                    ValueView::Package(class_name) => !self.multi_dispatch_type_cacheable(
                        class_name,
                        method_sym,
                        class_name.as_str(),
                        method,
                    ),
                    _ => true,
                });
        // An only method's `where` clauses are asked per call: as the plan's
        // guard, or else by the fast binder (`MethodDef::where_prologue`).
        if !def.is_multi
            && def
                .param_defs
                .iter()
                .any(|pd| pd.where_constraint.is_some())
        {
            match crate::runtime::where_plan_cache::only_method_where_guard(def, args) {
                Some(Some(guard)) => where_guard = Some(guard),
                Some(None) => return None,
                None => {}
            }
        }
        // `.new` on an object of a built-in class constructs from its type
        // object (`new_on_builtin_instance_target`).
        let builtin_new = method_sym == crate::sym!("new")
            && match target.view() {
                ValueView::Instance { class_name, .. } | ValueView::Package(class_name) => !self
                    .types
                    .user_declared_classes
                    .contains(class_name.as_str()),
                _ => true,
            };
        if builtin_new
            || (private && def.is_multi)
            || crate::builtins::method_table::native_array_result::retypes(method)
            || multi_unplannable
            || def.deprecated_message.is_some()
            // A `does` target binds through the argument's container by a
            // path the fast binder does not take. A parameter that may alias
            // the caller's container (sigilless, `is rw`, `is raw`) binds by
            // where the argument came from, which the call site's argument
            // sources tell and the type key does not: such a plan re-checks
            // the sources on every replay (`container_params`).
            || def.param_defs.iter().any(|pd| pd.is_does_target())
            // Whether an omitted `:$!x = Num` has its type at hand is asked per
            // call (`omitted_type_default`), which a plan's key does not fix.
            || def.param_defs.iter().enumerate().any(|(idx, pd)| {
                crate::value::attr_twigil_base(&pd.name).is_some()
                    && super::vm_type_default_param::type_default_site(def, idx).is_some()
            })
            || !args.iter().all(plan_arg_kind_ok)
        {
            return None;
        }
        let cc = def.compiled_code.as_ref()?;
        // A guarded plan's guard runs the winner's `where` clauses on every
        // replay, as the dispatch does before trusting them.
        let gate = if where_guard.is_some() {
            self.method_fast_gate_with::<true>(def, cc, owner.as_str(), target, args)
        } else {
            self.method_fast_gate(def, cc, owner.as_str(), target, args)
        };
        if !gate.fast || gate.has_rw_params {
            return None;
        }
        let receiver = match target.view() {
            ValueView::Instance { class_name, .. } => class_name,
            ValueView::Package(name) => name,
            _ => return None,
        };
        let lean = super::vm_method_lean_frame::lean_frame_eligible(
            self,
            def,
            cc,
            owner,
            receiver,
            gate.can_skip_merge || gate.merge_is_name_carry_only,
            where_guard.is_some(),
        );
        let fills = lean
            .then(|| super::vm_method_lean_shapes::omitted_positional_fills(def, args))
            .flatten();
        let lean = fills.is_some();
        let fills = fills.unwrap_or_default();
        let per_call_args = !fills.is_empty()
            || def.param_defs.iter().any(|pd| {
                pd.type_constraint.as_deref().is_some_and(|tc| {
                    let (base, _) = crate::runtime::types::strip_type_smiley(tc);
                    self.types.constraint_is_subset(base)
                })
            });
        // A slot frame has no overlay to carry anything out of. A merge the
        // gate keeps only for the runtime-name carry (`merge_is_name_carry_only`:
        // the body calls something) is no reason to refuse one: a callee's
        // writes land in the env handle the slot frame shares with its caller,
        // which is where the lean frame's carry would have put them. The body
        // itself writes no name (`slot_frame_body_ok`).
        if lean && super::vm_method_slot_frame::direct_frame_why() {
            super::vm_method_slot_frame::report_slot_frame_refusal(
                def,
                cc,
                owner,
                method_sym,
                gate.can_skip_merge || gate.merge_is_name_carry_only,
            );
        }
        // The return spec a slot frame checks, and the name its check holds
        // to the global type per call (`slot_return_guard`).
        let slot_return = if lean {
            self.slot_return_guard(def, owner)
        } else {
            None
        };
        let slot_frame = lean
            && super::vm_method_slot_frame::direct_frame_enabled()
            && (gate.can_skip_merge || gate.merge_is_name_carry_only)
            && slot_return.is_some()
            && super::vm_method_slot_frame::slot_frame_body_ok(def, cc, owner)
            // A CStruct keeps its fields in native memory, which the slot
            // frame's attribute-cell read does not reach.
            // A type object has no attribute cell: its attribute reads take
            // the general ops, which raise the type object's error.
            && (!super::vm_method_slot_frame::slot_body_reads_attrs(cc)
                || (attributes.is_some() && self.cstruct_class_name(owner.as_str()).is_none()));
        // A mixin owner another thread may publish is asked anew per call
        // (`method_body_package` reads `published_mixins`, which no registry
        // write of this interpreter moves).
        let facts = (!self.types.published_mixins.may_hold(owner.as_str())).then(|| {
            let owner_is_role = self.types.is_role(owner.as_str());
            MethodFrameFacts {
                owner_is_role,
                has_role_bindings: self.types.method_has_role_bindings(
                    def,
                    owner.as_str(),
                    receiver.as_str(),
                ),
                body_package: self.method_body_package(owner.as_str(), owner, def),
                role_context: MethodFrameFacts::role_context_of(owner_is_role, owner, def),
            }
        });
        let slot_replay = slot_frame
            .then(|| super::vm_method_slot_replay::slot_replay_of(cc))
            .flatten();
        let slot_body = (slot_frame && slot_replay.is_none())
            .then(|| std::sync::Arc::new(super::vm_method_slot_frame::slot_frame_body_code(cc)));
        // A kernel reads the receiver's attribute cell.
        // A kernel finalizes without a return spec.
        let (kernel, kernel_body) = match (&slot_body, attributes.is_some()) {
            (_, false) => (None, None),
            (Some(_), true) if def.return_type.is_some() => (None, None),
            (Some(body), true) => (
                super::vm_method_kernel::MethodKernel::compile(def, cc, body, owner),
                Some(std::sync::Arc::clone(body)),
            ),
            // A lean body the slot frame refuses only for its construction
            // (`C.new(k => e, ...)` reads the class by name): its kernel runs
            // the construction as the site's memo builds it.
            // Or one whose leading `return if ...` the kernel answers, the
            // frame running the rest (`MethodKernel::compile_guard`). Or one
            // the slot frame refuses for an `@!a.elems` read, which the
            // kernel answers from the attribute cell (`KOp::AttrElems`).
            (None, true)
                if lean
                    && (gate.can_skip_merge || gate.merge_is_name_carry_only)
                    && super::vm_method_slot_frame::slot_frame_flags_ok_but_return(def, cc) =>
            {
                use super::vm_method_kernel::MethodKernel;
                let kernel = match def.return_type.as_deref() {
                    None => MethodKernel::compile(def, cc, cc, owner)
                        .filter(|k| !k.ctors.is_empty() || k.reads_attr_aggregates())
                        .or_else(|| MethodKernel::compile_guard(def, cc, owner, false)),
                    Some("Nil") => MethodKernel::compile_guard(def, cc, owner, true),
                    Some(_) => None,
                };
                let body = kernel
                    .as_ref()
                    .and_then(|_| def.compiled_code.as_ref().map(std::sync::Arc::clone));
                (kernel.filter(|_| body.is_some()), body)
            }
            (None, true) => (None, None),
        };
        let slot_atomic_names = if slot_frame {
            super::vm_method_slot_frame::slot_frame_atomic_names(cc)
        } else {
            Default::default()
        };
        let lean_but_slurpy = !lean
            && where_guard.is_none()
            && def.has_light_array_slurpy()
            && super::vm_method_lean_frame::lean_frame_eligible_with(
                self,
                def,
                cc,
                owner,
                receiver,
                gate.can_skip_merge || gate.merge_is_name_carry_only,
                super::vm_method_lean_frame::LeanShapes::SlurpyMethod,
            );
        let lean_but_defaults = !lean
            && !lean_but_slurpy
            && where_guard.is_none()
            && super::vm_method_lean_frame::lean_frame_eligible_with(
                self,
                def,
                cc,
                owner,
                receiver,
                gate.can_skip_merge || gate.merge_is_name_carry_only,
                super::vm_method_lean_frame::LeanShapes::DefaultedMethod,
            );
        let named_slurpy = crate::vm::vm_method_named_slurpy::method_has_light_named_slurpy(def);
        let spelled_types = def.param_defs.iter().enumerate().all(|(idx, pd)| {
            pd.named
                || !def.user_typed(idx)
                || pd
                    .type_constraint
                    .as_deref()
                    .is_none_or(|tc| super::vm_method_user_named::spelled_user_type(self, pd, tc))
        });
        Some(std::sync::Arc::new(MethodCallPlan {
            owner,
            spelled_types,
            def: std::sync::Arc::clone(def),
            can_skip_merge: gate.can_skip_merge,
            lean,
            slot_frame,
            slot_return_guard: slot_return.flatten().filter(|_| slot_frame),
            slot_overlay: slot_frame && super::vm_method_slot_frame::slot_body_declares(cc),
            slot_marks_params: slot_frame
                && super::vm_method_slot_frame::slot_body_passes_params(def, cc, owner)
                    == Some(true),
            attr_defaults: self
                .types
                .attr_default_classes(owner.as_str(), receiver.as_str()),
            container_params: def.has_container_params(),
            private,
            lean_but_slurpy,
            lean_but_defaults,
            installs_role_bindings: lean_but_defaults
                && self
                    .types
                    .method_has_role_bindings(def, owner.as_str(), receiver.as_str())
                && !self.method_sees_no_role_binding(def, cc, owner.as_str(), receiver.as_str()),
            named_slurpy,
            array_slurpy: def.has_light_array_slurpy().then(|| {
                def.param_defs
                    .iter()
                    .filter(|pd| !pd.is_invocant && !pd.slurpy && !pd.named)
                    .count()
            }),
            arg_sources_unread: (lean || lean_but_slurpy || lean_but_defaults)
                && !def.has_container_params()
                && !named_slurpy
                && super::vm_method_lean_frame::lean_reads_no_arg_sources(def)
                && !self.deferral_takes_containers(receiver, method_sym),
            kernel,
            kernel_body,
            slot_body,
            slot_replay,
            slot_atomic_names,
            facts,
            where_guard: where_guard
                .map(|guard| super::vm_method_call_plan_where::GuardedLink { guard, next: None }),
            fills,
            per_call_args,
            spec: Default::default(),
        }))
    }
}

impl MethodCallPlan {
    /// The plan's kernel and its body, unless the kernel gave up on the
    /// arguments the calls bring: the specializing tier has the method then.
    // Cost: O(1).
    #[inline]
    pub(super) fn live_kernel(
        &self,
    ) -> Option<(&super::vm_method_kernel::MethodKernel, &CompiledCode)> {
        let (kernel, body) = (self.kernel.as_ref()?, self.kernel_body.as_deref()?);
        (!kernel.disabled.load(std::sync::atomic::Ordering::Relaxed)).then_some((kernel, body))
    }

    /// The code a compiled body of the method is made from: the slot frame's
    /// copy when the plan has one, else the method's own.
    // Cost: O(1).
    pub(super) fn spec_body_code(&self) -> Option<&CompiledCode> {
        match self.slot_body.as_deref() {
            Some(slot_body) if self.slot_replay.is_none() => Some(slot_body),
            _ => self.def.compiled_code.as_deref(),
        }
    }

    /// Whether a call replays on the lean frame when its arguments pass the
    /// per-call checks: the plan's body passed that frame's tests.
    // Cost: O(1).
    #[inline]
    pub(super) fn runs_lean(&self) -> bool {
        self.lean || self.lean_but_slurpy || self.lean_but_defaults
    }

    /// Whether no parameter of the method can keep or write the container of
    /// an argument: the lean frame, whose shapes have no `is rw`, raw, capture
    /// or `*%h` parameter, and whose body neither reads `%_` nor hands its
    /// arguments on to the next candidate.
    // Cost: O(1).
    #[inline]
    pub(super) fn binds_only_values(&self) -> bool {
        self.lean && self.arg_sources_unread && !self.container_params && !self.named_slurpy
    }

    /// How this plan's lean frame checks its user-typed arguments.
    // Cost: O(1).
    #[inline]
    pub(super) fn arg_types(&self) -> super::vm_method_user_named::LeanArgTypes {
        super::vm_method_user_named::LeanArgTypes::Method {
            owner: self.owner,
            spelled: self.spelled_types,
        }
    }

    /// `args` with the omitted optional parameters' values after them.
    // Cost: O(1) for a plan with no fills; O(a) otherwise, a = arguments.
    #[inline]
    pub(super) fn filled_args<'a>(&self, args: &'a [Value]) -> std::borrow::Cow<'a, [Value]> {
        if self.fills.is_empty() {
            return args.into();
        }
        args.iter().chain(self.fills.iter()).cloned().collect()
    }
}

impl crate::runtime::resolution_caches::ResolutionCaches {
    /// Ask the dispatch tail now starting for `key` to record its outcome
    /// (see [`Interpreter::install_method_call_plan`]).
    // Cost: O(a), a = argument type keys (the key is cloned).
    pub(crate) fn want_method_call_plan(&mut self, key: &crate::runtime::PlainMethodLaneKey) {
        self.method_call_plan_candidate = Some(key.clone());
    }
}

impl crate::runtime::type_state::TypeState {
    /// How many classes of `class`'s MRO declare a private method `name`
    /// (counting at most two).
    // Cost: O(m), m = the class's MRO length.
    fn private_method_declarers(&mut self, class: &str, name: &str) -> usize {
        let mro = self.class_mro(class);
        let registry = self.registry();
        mro.iter()
            .filter(|cn| {
                registry
                    .get_method_overloads_with_role_fallback(cn.as_str(), name)
                    .is_some_and(|defs| defs.iter().any(|d| d.is_private))
            })
            .take(2)
            .count()
    }
}
