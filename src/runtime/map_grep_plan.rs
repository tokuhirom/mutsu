//! The loop-invariant half of an inline `.map`/`.grep` loop (#10187).
//!
//! The inline loops (`eval_map_over_items`, `eval_map_over_items_rw_into`,
//! `eval_grep_over_items_with_mutated`) run a callback's body through
//! `run_reuse` instead of a full closure call. Before the first element they
//! compile the body, classify every captured name (does the capture overwrite
//! the consuming frame's binding, or yield to it?) and list every name the
//! loop binds or the body declares, so all of them can be put back afterwards.
//! None of that depends on the elements, and almost none of it on the frame
//! doing the consuming.
//!
//! A deferred `.map`/`.grep` consumed by a `for` loop or an `Iterator` runs
//! that loop once per element (a one-element prefix pull, #9936/#10186), so
//! the per-loop setup used to be paid per element: ~3x the per-element cost
//! of the bulk loop. [`InlineLoopPlan`] is that setup, computed once and kept
//! in the Seq's [`MapGrepPlanSlot`]; each pull then pays only the env swap
//! ([`Interpreter::enter_inline_loop_env`] / [`Interpreter::leave_inline_loop_env`]),
//! the bind and the body. A bulk loop builds the same plan in a throwaway
//! slot, so both drive one implementation.
//!
//! Only the part that is a pure function of the callback is cached. What the
//! *consuming* frame contributes — whether it already holds a captured name,
//! its current topic — is read again on every pull, because a stream can be
//! pulled from different frames (an `Iterator` handed to another routine).
//! The one ambient compiler input, `lexically_in_routine`, is part of the
//! plan's key.

use super::*;
pub(crate) use crate::map_grep_plan_data::{
    CaptureKey, InlineLoopKind, InlineLoopPlan, MapGrepPlanSlot,
};
use crate::opcode::{CompiledCode, OpCode};
use crate::symbol::Symbol;
use crate::value::SubData;
use std::sync::Arc;

/// The consuming frame's bindings an inline loop displaced, put back by
/// [`Interpreter::leave_inline_loop_env`].
pub(crate) struct SavedLoopBindings {
    /// The return-target record of the consuming frame.
    exit_target: Option<crate::routine_frame::ExitTarget>,
    bindings: Vec<(Symbol, PriorInlineBinding)>,
    fixtures_mark: Option<usize>,
    /// The readonly scope of the loop (`LexicalState::exit_readonly_frame`),
    /// in which the block's outer variables are as read-only as where it was
    /// made, whatever the consuming frame says of its own ones.
    readonly_mark: Option<usize>,
    /// How many write-backs were pending when the loop began.
    pending_writebacks: usize,
    /// The side frame of the loop's block (`enter_loop_block_frame`).
    block_frame: Option<usize>,
}

#[derive(Debug, PartialEq)]
enum PriorInlineBinding {
    Value(Value),
    Tombstone,
    Absent,
}

/// The binding an inline loop must restore when it leaves the consuming
/// frame. A caller's binding, or the synthetic topic of an owning frame,
/// remains visible without installing a copy in this frame.
#[inline]
fn prior_inline_binding(env: &Env, key: Symbol) -> PriorInlineBinding {
    let (value, tombstoned) = env.binding_state_in_frame(key);
    match (value, tombstoned) {
        (Some(value), _) => PriorInlineBinding::Value(value.clone()),
        (None, true) => PriorInlineBinding::Tombstone,
        (None, false) => PriorInlineBinding::Absent,
    }
}

/// `MapGrepPlanSlot` methods kept beside their callers: `MapGrepPlanSlot` lives in `mutsu-core`,
/// and an inherent method has to live in its type's crate (ADR-22524 D2).
pub(crate) trait MapGrepPlanSlotSourceExt: Sized {
    fn for_source(immutable: bool) -> Self;
    fn over(self, source: &Value) -> Self;
    fn item_decides_topic(&self, site_decided: bool) -> bool;
}

impl MapGrepPlanSlotSourceExt for MapGrepPlanSlot {
    /// An empty slot for a Seq whose source is `immutable` (an immutable
    /// `List` value); see [`MapGrepPlanSlot::immutable_source`].
    // Cost: O(1).
    fn for_source(immutable: bool) -> Self {
        Self {
            immutable_source: immutable,
            ..Self::default()
        }
    }

    /// This slot for a loop over `source`; see
    /// [`MapGrepPlanSlot::one_value_source`].
    // Cost: O(1).
    fn over(self, source: &Value) -> Self {
        Self {
            one_value_source: crate::vm::vm_multidim_level_read::is_core_scalar(
                source.descalarize(),
            ),
            array_source: holds_element_containers(source),
            ..self
        }
    }

    /// Whether each item says if the callback's implicit topic is writable:
    /// `site_decided` when the call's spelling already answered it.
    // Cost: O(1).
    fn item_decides_topic(&self, site_decided: bool) -> bool {
        self.one_value_source || self.immutable_source && !site_decided
    }
}

/// Whether `source` is an `Array`, whose elements are containers.
// Cost: O(1).
pub(crate) fn holds_element_containers(source: &Value) -> bool {
    matches!(source.view(), ValueView::Array(_, kind) if !kind.is_immutable_list())
}

/// The address a plan is keyed by.
// Cost: O(1).
pub(crate) fn sub_origin(data: &SubData) -> usize {
    std::ptr::from_ref(data) as usize
}

/// Elements an inline map/grep loop binds per call: the positional params
/// not supplied by `.assuming`, a slurpy parameter not counted, at least one.
// Cost: O(1).
pub(crate) fn inline_loop_arity(data: &SubData) -> usize {
    let slurpies = data.param_defs.iter().filter(|pd| pd.slurpy).count();
    data.params
        .len()
        .saturating_sub(slurpies)
        .saturating_sub(data.assumed_positional.len())
        .max(1)
}

/// `MapGrepPlanSlot` methods kept beside their callers: `MapGrepPlanSlot` lives in `mutsu-core`,
/// and an inherent method has to live in its type's crate (ADR-22524 D2).
pub(crate) trait MapGrepPlanSlotMapGrepPlanExt: Sized {
    fn take_first_phaser(&mut self, has_element: bool) -> bool;
    fn last_phaser_due(&self) -> bool;
    fn take_last_phaser(&mut self, ended: bool) -> bool;
    fn prefix_pullable(&mut self, compute: impl FnOnce() -> bool) -> bool;
    fn callback_package(
        &mut self,
        compute: impl FnOnce() -> Option<Symbol>,
    ) -> Option<Symbol>;
    fn native_rw_candidate(
        &mut self,
        origin: usize,
        compute: impl FnOnce() -> bool,
    ) -> bool;
}

impl MapGrepPlanSlotMapGrepPlanExt for MapGrepPlanSlot {
    /// Whether the loop about to run must fire the callback's `FIRST`: once
    /// per Seq, when its first element is about to be read.
    // Cost: O(1).
    fn take_first_phaser(&mut self, has_element: bool) -> bool {
        let fire = has_element && !self.first_fired;
        self.first_fired |= fire;
        fire
    }

    /// Whether `FIRST` ran and `LAST` has not: a pull that finds the source
    /// already read to its end runs the loop once more to fire it.
    // Cost: O(1).
    fn last_phaser_due(&self) -> bool {
        self.first_fired && !self.last_fired
    }

    /// Whether the loop that just ended must fire the callback's `LAST`: once
    /// per Seq, when the iteration ended (`ended`: the source ran out or the
    /// callback said `last`) after `FIRST` ran.
    // Cost: O(1).
    fn take_last_phaser(&mut self, ended: bool) -> bool {
        let fire = ended && self.first_fired && !self.last_fired;
        self.last_fired |= fire;
        fire
    }

    /// The cached prefix-pullability verdict, or `compute`'s answer, cached.
    /// Only a Seq's own slot may use this: the verdict is not keyed.
    // Cost: O(1) on a hit; `compute` otherwise.
    fn prefix_pullable(&mut self, compute: impl FnOnce() -> bool) -> bool {
        *self.prefix_pullable.get_or_insert_with(compute)
    }

    /// The cached callback package, or `compute`'s answer, cached. Only a
    /// Seq's own slot may use this: the answer is not keyed.
    // Cost: O(1) on a hit; `compute` otherwise.
    fn callback_package(
        &mut self,
        compute: impl FnOnce() -> Option<Symbol>,
    ) -> Option<Symbol> {
        *self.callback_package.get_or_insert_with(compute)
    }

    /// The cached native-rw-loop verdict for the callback at `origin`, or
    /// `compute`'s answer, cached.
    // Cost: O(1) on a hit; `compute` otherwise.
    fn native_rw_candidate(
        &mut self,
        origin: usize,
        compute: impl FnOnce() -> bool,
    ) -> bool {
        match self.native_rw_candidate {
            Some((o, verdict)) if o == origin => verdict,
            _ => {
                let verdict = compute();
                self.native_rw_candidate = Some((origin, verdict));
                verdict
            }
        }
    }
}

/// Whether the block's `$_` is a parameter of its own that reads the element
/// only: `-> $_ { … }`, without `is rw`, `is raw` or `is copy`.
// Cost: O(p), p = parameters.
fn topic_is_readonly_param(data: &SubData) -> bool {
    !data.is_rw
        && data.params.iter().any(|name| name == "_")
        && data
            .param_defs
            .iter()
            .all(|pd| pd.name != "_" || !pd.sigilless && pd.traits.is_empty())
        && !super::resolution_map_grep::sub_is_whatever_code(data)
}

impl Interpreter {
    /// The plan for running `data` through the inline loop `kind`: the one in
    /// `slot` when it was built for this callback in this compile context,
    /// otherwise a new one, stored in `slot`.
    // Cost: O(1) on a hit; otherwise one body compile (cached across calls by
    // `compile_loop_block_cached`) plus O(c + d), c = captured names, d =
    // names the body declares.
    pub(crate) fn inline_loop_plan(
        &mut self,
        data: &SubData,
        kind: InlineLoopKind,
        slot: &mut MapGrepPlanSlot,
    ) -> Arc<InlineLoopPlan> {
        if let Some(plan) = self.cached_inline_loop_plan(data, kind, slot) {
            return plan;
        }
        let lexically_in_routine = !self.routine_stack.is_empty();
        let site_decided = data
            .compiled_code
            .as_ref()
            .is_some_and(|cc| cc.topic_site_decided);
        if !slot.array_source
            && data.compiled_code.as_ref().is_some_and(|cc| cc.topic_by_item)
        {
            slot.immutable_source = true;
        }
        // Every closure of a capture-free body has the same plan (#22833).
        if let Some(plan) =
            self.shared_inline_loop_plan(data, kind, slot, lexically_in_routine, site_decided)
        {
            return plan;
        }
        // Closures of one body that capture the same shape share a plan
        // (ADR-22833 Amendment 1).
        if let Some(plan) =
            self.shape_inline_loop_plan(data, kind, slot, lexically_in_routine, site_decided)
        {
            return plan;
        }
        let mut plan =
            self.build_inline_loop_plan(
                data,
                kind,
                sub_origin(data),
                lexically_in_routine,
                slot.pair_values_copied,
            );
        plan.topic_per_element =
            slot.item_decides_topic(site_decided) && !plan.keeps_outer_topic;
        let plan = Arc::new(plan);
        slot.inline = Some(plan.clone());
        plan
    }

    /// The plan in `slot`, when it was built for `data` and `kind` in the
    /// current compile context. Its presence also answers the loops' routing
    /// question — only a callback the inline loop accepts ever gets a plan —
    /// so a loop that finds one skips its call-path checks.
    // Cost: O(1).
    pub(crate) fn cached_inline_loop_plan(
        &self,
        data: &SubData,
        kind: InlineLoopKind,
        slot: &MapGrepPlanSlot,
    ) -> Option<Arc<InlineLoopPlan>> {
        let plan = slot.inline.as_ref()?;
        let same_callback = if plan.origin == 0 {
            data.compiled_code
                .as_ref()
                .is_some_and(|cc| Arc::as_ptr(cc) as usize == plan.shared_code)
                && super::map_grep_plan_shared::shares_inline_plan(data)
        } else {
            plan.origin == sub_origin(data)
        };
        (same_callback
            && plan.kind == kind
            && plan.pair_values_copied == slot.pair_values_copied
            && plan.lexically_in_routine != self.routine_stack.is_empty())
        .then(|| plan.clone())
    }

    // Cost: see `inline_loop_plan`.
    pub(super) fn build_inline_loop_plan(
        &mut self,
        data: &SubData,
        kind: InlineLoopKind,
        origin: usize,
        lexically_in_routine: bool,
        pair_values_copied: bool,
    ) -> InlineLoopPlan {
        let copied_pair_topic =
            pair_values_copied && super::resolution_map_grep::copied_pair_topic_block(data);
        let appends_value = matches!(kind, InlineLoopKind::Map | InlineLoopKind::MapRw);
        let (code, fns) = self.compile_loop_block_cached(data, copied_pair_topic, appends_value);
        let param_syms: Vec<Symbol> = data.params.iter().map(|p| data.param_storage_sym(p)).collect();
        let mut temporaries: Vec<Symbol> = Vec::with_capacity(param_syms.len() + 3);
        let push = |temporaries: &mut Vec<Symbol>, k: Symbol| {
            if !temporaries.contains(&k) {
                temporaries.push(k);
            }
        };
        for &p in &param_syms {
            push(&mut temporaries, p);
        }
        // A sigilless param (`-> \x`, stored under its term key) has its
        // readonly marker written into the consuming frame's env on entry. Left
        // behind, the marker made a later `$x is rw` parameter of an unrelated
        // call read as readonly (#11429).
        for p in data.params.iter() {
            if crate::runtime::term_names::term_spelling(p).is_some() {
                push(&mut temporaries, crate::runtime::sigilless_readonly_key(p));
            }
        }
        // An `is rw`/`is raw` scalar param shares its bare name with a live
        // enclosing sigilless `\x`; the loop drops that marker for the param's
        // own scope (`eval_map_over_items_rw_into`), so it is restored on exit
        // (#11700).
        for pd in data.param_defs.iter() {
            if pd.traits.iter().any(|t| t == "rw" || t == "raw") {
                push(
                    &mut temporaries,
                    crate::runtime::sigilless_readonly_key(&pd.storage_name()),
                );
            }
        }
        push(&mut temporaries, crate::symbol::wk::topic());
        push(&mut temporaries, crate::symbol::wk::topic_sigiled());
        if kind == InlineLoopKind::Grep {
            push(&mut temporaries, crate::symbol::wk::grep_topic_source());
        }
        // The body's own `my` names run in the consuming frame's env, so an
        // enclosing lexical of the same name would be clobbered on exit (zef's
        // `provides-spec-matcher` clobbered the calling method's `$spec`
        // param this way). A
        // declared name that is also a free var refers to the outer binding
        // (used before its declaration) and is left alone. A `my $*x`
        // redeclaration is block-private too (roast S32-io/indir.t's
        // `my $*CWD = $_` in a `.map`), and gets no free-var exemption:
        // dynamic reads compile to by-name lookups, so a declared-and-read
        // dynamic always registers as a free var.
        // The same holds for the name's type record: an untyped `my $name`
        // in the body removes the record of the enclosing `my P $name`, and a
        // typed one replaces it, so the record is put back too (#21148).
        // The readonly marker of a term the body declares is always its own.
        // So does the alias record a `:=` of the body leaves under the name.
        let binds = code.ops.iter().any(|op| {
            matches!(op, OpCode::BindLocalScalar { .. } | OpCode::MarkBindContext)
        });
        for &k in &code.my_declared_sym {
            if k.as_str().starts_with(crate::term_names::TERM_PREFIX) {
                push(&mut temporaries, crate::meta_ns::MetaNs::SigillessReadonly.key(k));
            }
            if !code.free_var_syms.contains(&k) {
                push(&mut temporaries, k);
                push(&mut temporaries, crate::runtime::runtime_var_meta::type_meta_key_for_sym(k));
                if binds {
                    push(&mut temporaries, crate::runtime::runtime_var_meta::sigilless_alias_key_for_sym(k));
                }
            }
        }
        for &k in &code.dynamic_declared_sym {
            push(&mut temporaries, k);
        }
        // A `state $name` of the body is bound in the consuming frame too: the
        // value lives on in the closure's state, not under the name (#26027).
        for op in code.ops.iter() {
            if let OpCode::StateVarInit(slot, _) = op {
                let k = Symbol::intern(&code.locals[*slot as usize]);
                if !code.free_var_syms.contains(&k) {
                    push(&mut temporaries, k);
                    push(&mut temporaries, crate::runtime::runtime_var_meta::type_meta_key_for_sym(k));
                }
            }
        }
        let free_vars = data
            .compiled_code
            .as_ref()
            .map(|cc| cc.capture_free_var_set());
        let body_names_only_what_it_mentions = !code.static_name_lookup
            && !code.ops.iter().any(|op| {
                matches!(
                    op,
                    OpCode::RegisterDecl(..)
                        | OpCode::RoutineScope { .. }
                        | OpCode::PackageScope { .. }
                        | OpCode::RegisterSubset { .. }
                        | OpCode::MakeAnonSub(..)
                        | OpCode::MakeAnonSubParams(..)
                        | OpCode::MakeLambda(..)
                        | OpCode::MakeBlockClosure(..)
                        | OpCode::MakeGather(..)
                )
            });
        let keep = |k: &Symbol| -> bool {
            // The WhateverCode marker is the closure's identity, read from
            // its own env (`sub_is_whatever_code`); the body never reads it,
            // and no capture keeps it (`capture_never_keeps_resolved`).
            // Installing it in the consuming frame for every pull cost a
            // save, an insert and a restore per `.map` (#22833).
            if *k == crate::symbol::well_known::callable_type() {
                return false;
            }
            // A captured type or enum name the body never mentions is
            // not worth installing in the consuming frame and putting
            // back again for every element: the program's own names
            // (`CookieName`, `Path`, ...) are in every closure's capture
            // once a module is loaded, and each cost a probe, an insert
            // and a remove per call (`@a.map(* * 2).grep(* > 4)`: 4x the
            // bare program with Cro loaded, #7817). Only a body that
            // cannot reach a name any other way qualifies: no nested
            // closure or routine, no by-name lookup.
            // A shared cell or a captured free variable wins over the
            // consuming frame's binding, but a name the body does not
            // mention (`mentions_name` covers its free variables) cannot be
            // read there, so that rule has nothing to decide for it.
            !(body_names_only_what_it_mentions
                && !temporaries.contains(k)
                && droppable_subject(k).is_some_and(|subject| {
                    !code.mentions_name(k) && !code.mentions_name(&subject)
                }))
        };
        // A routine of a scope around the block, which an `EVAL` in the body can
        // name too, is the one the block holds.
        let holds_routine = |k: &Symbol| {
            data.compiled_code.as_ref().is_some_and(|cc| {
                let mut held = cc.lexsub_refs.iter();
                !cc.lexsub_refs.is_empty()
                    && k.with_str(|k| {
                        k.strip_prefix('&')
                            .is_some_and(|k| held.any(|name| name.with_str(|name| name == k)))
                    })
            })
        };
        let mut captures: Vec<CaptureKey> = Vec::new();
        let mut take = |k: Symbol, v: &Value| {
            if keep(&k) {
                captures.push(CaptureKey {
                    name: k,
                    overwrites: super::resolution_map_grep::capture_wins_over_caller(
                        free_vars, &k, v,
                    ) || holds_routine(&k),
                    is_temporary: temporaries.contains(&k),
                });
            }
        };
        // A body that names only what it mentions keeps, from a shared
        // system-name layer of its capture, the keys with no subject and the
        // ones its mentioned names (or its temporaries) select: walking just
        // those, through the layer's memoized index, keeps exactly what the
        // filter keeps without visiting every system name in scope (a module
        // exporting hundreds of package arrays, #19352).
        let walked = body_names_only_what_it_mentions
            && code.mentioned_names().is_some_and(|mentioned| {
                let pick = |tier: &crate::env_tier::Tier| -> Vec<Symbol> {
                    let index = tier.plan_key_index(droppable_subject);
                    let mut keys = index.always.to_vec();
                    for name in mentioned.iter().chain(temporaries.iter()) {
                        if let Some(hits) = index.by_subject.get(name) {
                            keys.extend_from_slice(hits);
                        }
                    }
                    keys
                };
                data.env.for_each_capture_entry_sparse(&pick, &mut take)
            });
        if !walked {
            for (k, v) in data.env.iter() {
                take(*k, v);
            }
        }
        // The sparse walk must keep exactly what filtering every entry keeps.
        #[cfg(debug_assertions)]
        if walked {
            let mut sparse: Vec<Symbol> = captures.iter().map(|c| c.name).collect();
            let mut full: Vec<Symbol> = data.env.iter().map(|(k, _)| *k).filter(&keep).collect();
            sparse.sort_unstable_by_key(|s| s.as_str().to_string());
            full.sort_unstable_by_key(|s| s.as_str().to_string());
            debug_assert_eq!(
                sparse.iter().map(|s| s.as_str()).collect::<Vec<_>>(),
                full.iter().map(|s| s.as_str()).collect::<Vec<_>>(),
                "sparse capture walk disagrees with the filtered full walk"
            );
        }
        let keeps_outer_topic = super::resolution_map_grep::block_keeps_outer_topic(data);
        let topic_unobservable = !keeps_outer_topic
            && (copied_pair_topic
                || crate::compiler::for_topic_alias::topic_alias_unobservable(&data.body));
        let topic_slot = (topic_unobservable
            && super::resolution_map_grep::implicit_topic_block(data))
            .then(|| {
                let name = crate::symbol::wk::loop_topic();
                code.locals_sym.iter().position(|n| *n == name)
            })
            .flatten();
        let topic_env_free =
            topic_slot.is_some() && code_reads_topic_only_from_slot(&code, copied_pair_topic);
        let param_slots = super::map_grep_param_slots::slot_bound_param_slots(data, &code);
        InlineLoopPlan {
            kind,
            origin,
            shared_code: 0,
            lexically_in_routine,
            pair_values_copied,
            code,
            fns,
            param_syms,
            keeps_outer_topic,
            has_block_frame: !super::resolution_map_grep::sub_is_whatever_code(data),
            immutable_topic: !keeps_outer_topic
                && (data
                    .compiled_code
                    .as_ref()
                    .is_some_and(|cc| cc.immutable_topic)
                    || topic_is_readonly_param(data)),
            topic_per_element: false,
            topic_unobservable,
            topic_slot,
            topic_env_free,
            copied_pair_topic,
            block_authoritative: data
                .compiled_code
                .as_ref()
                .map(|cc| {
                    super::resolution_map_grep::frame_authoritative_set(
                        cc,
                        &data.authoritative_captures,
                        &data.own_cell_captures,
                    )
                })
                .unwrap_or_default(),
            temporaries,
            captures,
            param_slots,
        }
    }

    /// Merge the callback's captured env into the running env for an inline
    /// loop, saving every binding the loop is about to displace.
    ///
    /// Caller priority by default, with the exceptions every other closure-env
    /// merge makes (`call_sub_value`'s merge, `call_compiled_closure_with_topic`;
    /// the list is `capture_wins_over_caller`):
    ///
    ///  - `self` is lexical — the block's captured invocant wins.
    ///  - a captured `ContainerRef` is a shared container cell
    ///    (box-on-capture, ADR-0025/ADR-0055), the single source of truth for
    ///    its lexical; yielding to the caller silently resolved the closure's
    ///    own free variable to an unrelated same-named caller lexical
    ///    (ADR-0055 §1.2(b), through the `.map($f)` path). A dynamic variable
    ///    (`$*x`) keeps caller priority — it is dynamic-scope by design.
    ///  - a captured value for one of the block's own free variables wins for
    ///    the same reason: the binding it names is the one at the block's
    ///    creation site, never a same-named lexical live in the frame doing
    ///    the consuming. The cell rule alone covered only the `$`-scalars
    ///    `box_captured_lexicals` boxes, so an `@`/`%` free variable still
    ///    resolved to the caller's — visible whenever the pull happens in
    ///    another frame, which ADR-0058 made the normal case: `sub mk(@p) {
    ///    [1].map({ @p.elems }) }` consumed inside a routine with its own `@p`
    ///    read the consumer's, and in a recursive producer the callback read an
    ///    outer invocation's parameter, so the recursion never reached its base
    ///    case (the stack overflow that aborted
    ///    `roast/integration/99problems-21-to-30.t` when ADR-0058 step 3 landed).
    ///
    /// Every key the merge overwrites is saved, not just the ones it
    /// introduces: a nested map that overwrote a name the enclosing map had
    /// installed would otherwise leave its own value behind for the enclosing
    /// map's next iteration (`sub inner(@sizes) { map -> $e { map -> $g {...},
    /// inner(@sizes[1..*]) }, ['a','b'] }` read `@sizes` as the inner call's on
    /// iteration 2).
    // Cost: O(t + c), t = plan temporaries, c = captured names the body can
    // name (a type or enum name it never mentions is not in the plan).
    pub(crate) fn enter_inline_loop_env(
        &mut self,
        data: &SubData,
        plan: &InlineLoopPlan,
    ) -> SavedLoopBindings {
        let mut saved = Vec::with_capacity(plan.temporaries.len() + plan.captures.len());
        for &k in &plan.temporaries {
            // Only a binding owned by the consuming frame needs restoring.
            // A lookup through its caller can answer the routine-owned
            // synthetic Any topic; copying that answer back would turn an
            // absent frame binding into a real one after every loop.
            saved.push((k, prior_inline_binding(&self.env, k)));
        }
        for c in &plan.captures {
            let prior = if c.overwrites {
                // A lexical capture replaces this frame's binding, never a
                // caller's; the caller must not be copied into this frame on
                // exit. Dynamic captures below still give the caller priority.
                prior_inline_binding(&self.env, c.name)
            } else if self.env.contains_key_sym(c.name) {
                // Caller priority: nothing to install, nothing to save.
                continue;
            } else {
                PriorInlineBinding::Absent
            };
            let Some(v) = data.env.get_sym(c.name) else {
                continue;
            };
            // A body that assigns a captured name the consuming frame holds
            // as the very same binding (`current` identical to the capture, the
            // creator frame consuming its own closure) must leave its write in
            // the env: restoring `current` would drop it for a variable with no
            // cell to carry it (an env-only pointy/for parameter, `-> $a is
            // copy { (0..1).map({ $a += 10 }); $a }`). When the two differ the
            // consuming frame's binding is an unrelated lexical and is restored.
            let same_binding = c.overwrites
                && plan.code.free_var_writes.contains(&c.name)
                && matches!(&prior,
                    PriorInlineBinding::Value(current)
                        if crate::runtime::utils::container_identity_identical(current, v));
            if !c.is_temporary && !same_binding {
                saved.push((c.name, prior));
            }
            self.env.insert_sym(c.name, v.clone());
        }
        // The callback's `self` and `?CLASS` are its creator's (ADR-14843).
        let fixtures_mark = data.fixtures.clone().map(|f| {
            let mark = self.routine_stack.fixtures_len();
            self.routine_stack.push_scoped_fixtures(f);
            mark
        });
        let readonly_mark = data.captured_readonly.as_ref().map(|record| {
            let mark = self.lexicals.enter_readonly_frame();
            self.lexicals
                .reconcile_captured_names(record, &plan.code, false);
            mark
        });
        // The body leaves the routine it was written in, not the one it runs in.
        let exit_target = self.env.exit_target();
        if self.env.callable_id().is_some()
            && let Some(target) = crate::runtime::return_target::return_target_in_env(&data.env)
        {
            self.env.set_exit_target(Some(target));
        }
        SavedLoopBindings {
            exit_target,
            block_frame: plan.has_block_frame.then(|| self.enter_loop_block_frame()),
            bindings: saved,
            readonly_mark,
            fixtures_mark,
            pending_writebacks: self.coherence.pending_rw_writeback_sources.len(),
        }
    }

    /// Put back what [`Self::enter_inline_loop_env`] displaced, and queue the
    /// outer variables the body `written` (its code and parameters) assigns for
    /// the caller to refresh its slots from.
    ///
    /// A name put back is not queued: the body wrote the variable of the frame
    /// that made the block, and the consuming frame's variable of that name is
    /// another one (`sub t { my $n; g() }` where `g` maps a block that writes
    /// the file's `$n`).
    // Cost: O(s * p + w), s = saved bindings, p = write-backs queued by the loop,
    // w = the body's outer writes.
    pub(crate) fn leave_inline_loop_env(
        &mut self,
        saved: SavedLoopBindings,
        written: Option<(&CompiledCode, &[String])>,
    ) {
        self.env.set_exit_target(saved.exit_target);
        self.leave_loop_block_frame(saved.block_frame);
        if let Some(mark) = saved.readonly_mark {
            self.lexicals.exit_readonly_frame(mark);
        }
        if let Some(mark) = saved.fixtures_mark {
            self.routine_stack.truncate_fixtures(mark);
        }
        if let Some((code, params)) = written {
            self.coherence
                .record_eager_block_free_var_writeback(code, params);
        }
        let mut index = 0;
        self.coherence.pending_rw_writeback_sources.retain(|name| {
            index += 1;
            index <= saved.pending_writebacks
                || !saved
                    .bindings
                    .iter()
                    .any(|(k, _)| k.with_str(|k| k == name))
        });
        for (k, prior) in saved.bindings {
            match prior {
                PriorInlineBinding::Value(v) => {
                    self.env.insert_sym(k, v);
                }
                PriorInlineBinding::Tombstone => {
                    self.env.remove_sym(k);
                }
                PriorInlineBinding::Absent => {
                    self.env.unshadow_sym(k);
                }
            }
        }
    }
}

/// Whether `code` reads its topic only through its own slot: every op is a
/// slot read, a constant, or a built-in arithmetic, comparison or string
/// operator. Anything else might read `$_` from the env behind the slot's
/// back -- a by-name read, a closure, a boolified regex value (which matches
/// against the env's topic, v6.c), a call -- so its loop keeps binding the
/// topic in the env. A user infix operator is checked per loop run
/// (`USER_INFIX_DECLS`), since one can be declared after the plan is built.
// Cost: O(n), n = ops.
fn code_reads_topic_only_from_slot(code: &CompiledCode, copied_pair_topic: bool) -> bool {
    code.ops.iter().all(|op| {
        (copied_pair_topic && matches!(
            op,
            OpCode::Index { .. } | OpCode::MakePair | OpCode::ContainerizePair
        )) || matches!(
            op,
            OpCode::GetLocal(_)
                | OpCode::LoadConst(_)
                | OpCode::Add
                | OpCode::Sub
                | OpCode::Mul
                | OpCode::Div
                | OpCode::Mod
                | OpCode::IntDiv
                | OpCode::IntMod
                | OpCode::Pow
                | OpCode::Negate
                | OpCode::DivisibleBy
                | OpCode::NotDivisibleBy
                | OpCode::NumEq
                | OpCode::NumNe
                | OpCode::NumLt
                | OpCode::NumLe
                | OpCode::NumGt
                | OpCode::NumGe
                | OpCode::StrEq
                | OpCode::StrNe
                | OpCode::StrLt
                | OpCode::StrLe
                | OpCode::StrGt
                | OpCode::StrGe
                | OpCode::Concat
        )
    })
}

/// The name a captured key stands for when it is one a body can only reach by
/// naming it: a type, enum or constant name (`Pt`, `Cro::HTTP`), a sigilless
/// term (`\size`) or the readonly marker of one
/// (`__mutsu_sigilless_readonly::\size`), a lexical type's own key
/// (`\u{1}Foo`) or a `state` variable's metadata key
/// (`__mutsu_state_key::<name>`, read only for a free variable `<name>`), or a
/// non-global package array or hash (`@Pkg::X`, standing for the bare `@X`).
/// `None` for any other sigiled variable, a `&` code variable, a dynamic, any other
/// internal `__mutsu_*` key and a `?`/`=` special: those are read by machinery
/// that does not name them.
// Cost: O(1) after the first call per symbol (a memo probe); the first call
// is O(len).
fn droppable_subject(k: &Symbol) -> Option<Symbol> {
    // A pure function of the name's text, asked about every captured name each
    // time a Seq builds its plan: with a module loaded that is ~60 names per
    // `.map`/`.grep` call, so it is decided once per symbol (#7817).
    thread_local! {
        static MEMO: std::cell::RefCell<rustc_hash::FxHashMap<Symbol, Option<Symbol>>> =
            std::cell::RefCell::new(rustc_hash::FxHashMap::default());
    }
    if let Some(hit) = MEMO.with(|m| m.borrow().get(k).copied()) {
        return hit;
    }
    let subject = droppable_subject_uncached(k);
    MEMO.with(|m| m.borrow_mut().insert(*k, subject));
    subject
}

// Cost: O(len).
fn droppable_subject_uncached(k: &Symbol) -> Option<Symbol> {
    k.with_str(|s| {
        // A sigilless term's own metadata -- its readonly marker and its
        // `constant` marker -- is read only by code that names the term (a
        // store, a bind or a read of `X` looks up the key built from `\X`),
        // so it stands for the term as the term does.
        let term = s.strip_prefix("__mutsu_sigilless_readonly::").unwrap_or_else(|| {
            s.strip_prefix(crate::meta_ns::MetaNs::ConstantVar.prefix())
                .filter(|t| t.starts_with('\\'))
                .unwrap_or(s)
        });
        // An identifier may be any Unicode letter or digit (`\ℕ`, `\𝕀`): an
        // ASCII-only test kept a module's Unicode constants in every plan.
        let ident_char = |c: char| c.is_alphanumeric() || c == '_' || c == '-';
        let ident = |t: &str| !t.is_empty() && t.chars().all(ident_char);
        // A lexical type's own key (`\u{1}Foo`, `crate::term_names::lexical_type_key`)
        // is consulted only by a reader that names the type `Foo`.
        if let Some(name) = s.strip_prefix(crate::term_names::LEXICAL_TYPE_PREFIX) {
            return ident(name).then(|| Symbol::intern(name));
        }
        // A `state` variable's metadata key (`__mutsu_state_key::<name>`) is read
        // only for a free variable `<name>` of the running body.
        if let Some(name) = s.strip_prefix("__mutsu_state_key::") {
            return (!name.is_empty()).then(|| Symbol::intern(name));
        }
        if let Some(name) = term.strip_prefix('\\') {
            return ident(name).then(|| Symbol::intern(name));
        }
        // A package-qualified routine binding (`&Cro::Uri::encode-percents`) is
        // reached by its own name or, from inside its package, by the bare
        // tail; the tail stands for it.
        if let Some(qualified) = term.strip_prefix('&') {
            if !qualified.chars().all(|c| ident_char(c) || c == ':') {
                return None;
            }
            let (_, tail) = crate::qualified::split_qualified(Symbol::intern(qualified))?;
            return tail.with_str(ident).then_some(tail);
        }
        // A package array or hash (`@Math::Sequences::Integer::A000793`, the
        // key an `our` is stored under) is reached by its own name or, from
        // inside its package, by the bare `@A000793`; the bare form stands
        // for it, as for a routine above. A module that exports a few hundred
        // of them put every one into every plan's capture list (#19324).
        // `GLOBAL`/`PROCESS` variables are also reached through their dynamic
        // spelling (`@*x`), which the bare form does not cover, so they stay.
        if term.starts_with(['@', '%']) {
            let key = Symbol::intern(term);
            if !(crate::qualified::is_package_array(key) || crate::qualified::is_package_hash(key))
            {
                return None;
            }
            let var = crate::qualified::split_qualified_var(key)?;
            if var.pkg.is_empty() || matches!(var.pkg, "GLOBAL" | "PROCESS") || !ident(var.bare) {
                return None;
            }
            return Some(Symbol::intern(&format!("{}{}", var.sigil, var.bare)));
        }
        // Only a type-shaped name qualifies unmarked; a readonly marker is
        // always for a sigilless term.
        let type_like = term.as_bytes().first().is_some_and(u8::is_ascii_uppercase)
            && term
                .bytes()
                .all(|b| b.is_ascii_alphanumeric() || b == b'_' || b == b':');
        (std::ptr::eq(term, s) && type_like).then_some(*k)
    })
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn inline_loop_saves_only_the_consuming_frames_bindings() {
        let topic = crate::symbol::wk::topic();
        let captured_name = crate::sym!("inline_capture_from_caller");
        let mut caller = Env::new();
        caller.insert_sym(topic, Value::int(42));
        caller.insert_sym(captured_name, Value::int(7));
        let mut frame = Env::scoped_child(caller);
        frame.mark_owns_routine_state();

        // The topic lookup answers synthetic Any and the name lookup reaches
        // the caller, but neither is a binding this frame should restore.
        assert!(frame.get_sym(topic).is_some());
        assert!(frame.get_sym(captured_name).is_some());
        assert_eq!(prior_inline_binding(&frame, topic), PriorInlineBinding::Absent);
        assert_eq!(prior_inline_binding(&frame, captured_name), PriorInlineBinding::Absent);

        frame.insert_sym(topic, Value::int(3));
        frame.insert_sym(captured_name, Value::int(9));
        assert_eq!(prior_inline_binding(&frame, topic), PriorInlineBinding::Value(Value::int(3)));
        assert_eq!(prior_inline_binding(&frame, captured_name), PriorInlineBinding::Value(Value::int(9)));

        frame.remove_sym(captured_name);
        assert_eq!(prior_inline_binding(&frame, captured_name), PriorInlineBinding::Tombstone);
    }

    #[test]
    fn droppable_subject_memo_agrees_with_the_classification() {
        for name in [
            "CookieName",
            "Cro::HTTP::Header",
            "\\size",
            "__mutsu_sigilless_readonly::\\size",
            "&Cro::Uri::encode-percents",
            "$x",
            "@a",
            "?FILE",
            "__mutsu_state_key::__ANON_STATE#1__",
        ] {
            let k = Symbol::intern(name);
            let expected = droppable_subject_uncached(&k);
            // Twice: the first call fills the memo, the second reads it.
            assert_eq!(droppable_subject(&k), expected, "{name}");
            assert_eq!(droppable_subject(&k), expected, "{name} (memoized)");
        }
        assert!(droppable_subject(&crate::sym!("CookieName")).is_some());
        assert!(droppable_subject(&Symbol::intern("\u{1}Stream")).is_some());
        assert!(
            droppable_subject(&crate::sym!("__mutsu_state_key::__ANON_STATE#11__")).is_some()
        );
        assert!(droppable_subject(&crate::sym!("$x")).is_none());
    }

    #[test]
    fn a_unicode_term_and_its_metadata_stand_for_the_term() {
        let n = Some(crate::sym!("ℕ"));
        for key in [
            "\\ℕ",
            "__mutsu_sigilless_readonly::\\ℕ",
            "__mutsu_constant_var::\\ℕ",
        ] {
            assert_eq!(droppable_subject_uncached(&Symbol::intern(key)), n, "{key}");
        }
        assert_eq!(
            droppable_subject_uncached(&Symbol::intern("__mutsu_constant_var::\\N")),
            Some(crate::sym!("N"))
        );
        // Metadata of a sigiled variable is read by machinery that does not
        // name it, so it stays in the plan.
        for key in ["__mutsu_constant_var::x", "__mutsu_constant_var::@a", "?FILE"] {
            assert_eq!(droppable_subject_uncached(&Symbol::intern(key)), None, "{key}");
        }
    }
}
