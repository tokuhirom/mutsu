//! ADR-0121 D3: the default-constructor lane of `CallMethodMut`.
//!
//! `P.new(x => 1, y => 2)` compiles to `CallMethodMut`, which walks the same
//! long chain of speculative probes as any other method call (proto bodies,
//! exception delegates, lazy lists, junction autothreading, the storage
//! delegates, the native method table, ...) before
//! `try_compiled_method_mut_or_interpret_sym` reaches the native default
//! constructor. For a plain user class every probe answers "no" on every
//! call, and walking them cost more than building the instance did.
//!
//! This is a cache **in front of** the chain, the constructor twin of the
//! plain-method lane (`vm_call_method_plain_lane`): a set of classes whose
//! `.new` has been observed to walk the whole chain and land in the native
//! default constructor, so the next call goes straight there.
//!
//! # Why the memo cannot certify something that did not happen
//!
//! Every probe *returns* when it claims a call, so a dispatch that reaches the
//! native default constructor has been declined by every probe in between.
//! Reaching it is the proof, and the memo is written exactly there
//! ([`Interpreter::install_ctor_lane`]), not from a hand-audited list of
//! conditions.
//!
//! # What the key has to hold constant
//!
//! * **the receiver** is the key: a type object, never an instance;
//! * **the call shape** -- method `new`, no `.^`/`.!` modifier, not quoted, no
//!   accessor-ref marker, and every argument a string-keyed `Pair` whose value
//!   is not a `Junction` -- is required on both the install and the replay, so
//!   no probe's argument-shaped early-out (autothreading, positional-argument
//!   handling, the `push`-family and `AT-KEY`-family arms) can differ between
//!   them;
//! * **the registry** (methods, wraps, MRO) is pinned by
//!   `Registry::method_generation`: the lane is cleared with the other method
//!   caches in `refresh_method_caches_for_generation`;
//! * **the class shape** is pinned by the identity of the `NativeCtorPlan` the
//!   install saw. That plan is dropped at every class-shape mutation site (the
//!   MOP mutators clear it without a generation bump), so a replay whose plan
//!   is not the very same `Arc` misses instead of trusting an old verdict;
//! * **what the lane does not prove** is ruled out on the install side: a
//!   CUnion, a class the program did not declare, and a class with a builtin
//!   base never enter.
//!
//! A class with a `BUILD` or `TWEAK` in its MRO enters too (#17361): the
//! replay runs the same `try_native_default_construct`, BUILD and TWEAK
//! included, as the tail of the chain does. Those submethods are user code,
//! so the replay leaves the dispatch impure, as the chain's tail does
//! (`mro_has_build_or_tweak`), and collapses a scoped overlay env first.
//!
//! A miss, or a replay the constructor declines, falls through to the whole
//! chain unchanged.

use super::*;
use crate::value::ItemValueExt;

impl Interpreter {
    /// A built-in RakuAST type builds its node directly. User declarations,
    /// metamodel hooks and junction arguments keep ordinary method dispatch.
    // Cost: O(a + n), a = arguments, n = node constructor input.
    pub(super) fn try_internal_rakuast_constructor(
        &mut self,
        target: &Value,
        method: Symbol,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        if !crate::sym_in!(method, "new" | "from-identifier" | "from-value") {
            return None;
        }
        let class = target.package_symbol()?;
        let name = class.as_str();
        if !name.starts_with("RakuAST::")
            || self.types.user_declared_classes.contains(name)
            || self.types.registry().class_has_custom_how(name)
            || self.types.find_method_on(class)
            || self
                .types
                .registry()
                .method_name_ever_wrapped(method.as_str())
            || self.accessor_ref().get()
            || self.native_lever_a_user_override_sym(target, method)
            || args.iter().any(|arg| {
                let value = if arg.is_string_pair_value()
                    && let ValueView::Pair(_, value) = arg.view()
                {
                    value
                } else {
                    arg
                };
                value.is_junction_value() || value.is_proxy_value() || value.is_varref()
            })
        {
            return None;
        }
        (crate::rakuast_model::construct::construct(
            &crate::scope::NameScope::default(),
            name,
            method.as_str(),
            args,
        )
        .map_err(RuntimeError::from)
        .transpose())
        .map(|r| r.map(|i| i.to_value()))
    }

    /// Use the shared default constructor for named arguments or for
    /// positional elements of an Array/List subclass. Custom lookup,
    /// wrappers and user constructors keep ordinary method resolution.
    // Cost: O(a + m), a = arguments, m = MRO depth, plus construction.
    pub(super) fn try_internal_default_new(
        &mut self,
        target: &Value,
        method: Symbol,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        if method != crate::symbol::wk::new_method() {
            return None;
        }
        let class = target.package_symbol()?;
        if !self.types.user_declared_classes.contains(class.as_str())
            || self.types.registry().class_has_custom_how(class.as_str())
            || self.types.find_method_on(class)
            || self.types.method_wrapped_on(class, method)
            || self.accessor_ref().get()
            || self.types.mro_declares_user_new(class)
            || self
                .lookup_proto_method(class.as_str(), method.as_str())
                .is_some()
        {
            return None;
        }
        let mut has_positional = false;
        for arg in args {
            if arg.is_string_pair_value()
                && let ValueView::Pair(_, value) = arg.view()
            {
                if value.is_junction_value() {
                    return None;
                }
            } else {
                if arg.is_junction_value()
                    || arg.is_proxy_value()
                    || arg.is_varref()
                    || arg.is_container_ref()
                {
                    return None;
                }
                has_positional = true;
            }
        }
        if has_positional
            && !self
                .types
                .class_mro(class.as_str())
                .iter()
                .any(|ancestor| Self::is_positional_base(ancestor.as_str()))
        {
            return None;
        }
        let result = self.dispatch_new(target.clone(), args.to_vec());
        Some(self.materialize_exception_message_in_result(result))
    }

    /// Answer a lane hit: the native default constructor, run exactly as the
    /// full chain's tail runs it. `None` on a miss, or when the constructor
    /// declines, so the caller walks the whole chain.
    // Cost: O(1) to decide the hit; the construction itself is
    // `try_native_default_construct`'s.
    pub(super) fn try_ctor_lane(
        &mut self,
        class_sym: crate::symbol::Symbol,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        if !self.ctor_lane_hit(class_sym) {
            return None;
        }
        self.run_ctor_lane(class_sym, args)
    }

    /// [`Self::try_ctor_lane`] for a caller that has just asked
    /// [`Self::ctor_lane_hit`] for `class_sym` (the early form).
    // Cost: as `try_ctor_lane`, without the hit check.
    pub(super) fn run_ctor_lane(
        &mut self,
        class_sym: crate::symbol::Symbol,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        let installed = self.caches.ctor_lane.get(&class_sym)?;
        // The caller's env is left as it is, scoped or flat, as the general
        // `CallMethodMut` path leaves it: an attribute default expression or a
        // BUILD/TWEAK body reads the caller's lexicals through the scoped
        // chain, and a closure it creates flattens what it captures itself.
        // Collapsing the chain here cost a whole-scope copy per construction
        // (~18.5k instructions, #22118).
        let runs_submethods = installed.has_build || installed.has_tweak;
        let result = loan_env!(self, try_native_default_construct(class_sym, args))?;
        // Without a BUILD/TWEAK the construction cannot write the caller's
        // env; with one it is impure, exactly as the chain's tail leaves it.
        self.dispatch.method_dispatch_pure = !runs_submethods;
        crate::vm::vm_stats::record_dispatch_entry_outcome("callmethodmut", "ctor-lane");
        Some(result)
    }

    /// The class-level half of [`Self::try_ctor_lane_kv_at_site`]: the lane's plan
    /// for `class_sym` when the Pair-free entry could answer `Class.new` for
    /// it at all, whatever the arguments -- the early form's guards hold,
    /// the lane holds the class, its own default constructor answers, no
    /// BUILD/TWEAK binds from Pairs, and the construction kernel expresses
    /// the class. A caller that must do work to gather the values asks this
    /// first, so a class the kernel refuses costs no value reads.
    // Cost: O(1) once the class's kernel verdict is memoized: hash probes
    // and flag reads.
    pub(crate) fn ctor_lane_kv_class(
        &mut self,
        class_sym: crate::symbol::Symbol,
    ) -> Option<std::sync::Arc<crate::runtime::NativeCtorPlan>> {
        if self.caches.ctor_lane.is_empty()
            || self.accessor_ref().get()
            || self.types.find_method_on(class_sym)
            || self
                .types
                .method_wrapped_on(class_sym, crate::symbol::wk::new_method())
        {
            return None;
        }
        let installed = self.ctor_lane_hit_plan(class_sym)?;
        // The class's own default constructor, with no user `new` to ask.
        (installed.eligible
            && !installed.has_build
            && !installed.has_tweak
            && self.ctor_kernel_class_ok(class_sym, &installed))
        .then_some(installed)
    }

    /// [`Self::ctor_lane_kv_class`] for `self.bless(...)` on the type object
    /// `class_sym`: the bless lane holds the class (`vm_bless_lane`), so the
    /// native `bless` answers, and that is the same kernel.
    // Cost: as `ctor_lane_kv_class`.
    fn bless_lane_kv_class(
        &mut self,
        class_sym: crate::symbol::Symbol,
    ) -> Option<std::sync::Arc<crate::runtime::NativeCtorPlan>> {
        if !self.bless_lane_hit(class_sym)
            || self.types.find_method_on(class_sym)
            || self
                .types
                .method_wrapped_on(class_sym, crate::symbol::wk::bless_method())
        {
            return None;
        }
        let installed = std::sync::Arc::clone(self.caches.bless_lane.get(&class_sym)?);
        (!installed.has_build
            && !installed.has_tweak
            && self.native_bless_applies(&Value::package(class_sym))
            && self.ctor_kernel_class_ok(class_sym, &installed))
        .then_some(installed)
    }

    /// Answer `Class.new(name => value, ...)`, or `self.bless(...)` on a type
    /// object when `bless` is set, from a call site that passes
    /// its named arguments without building Pairs (`keys[i] => values[i]`),
    /// for a class the lane holds (see the module doc) whose construction the
    /// construction kernel expresses (`runtime/ctor_kernel.rs`, ADR-19399).
    /// `None`, with nothing done, otherwise: the caller then builds the Pairs
    /// and dispatches as before.
    ///
    /// The caller has settled the call shape the lane's key requires (method
    /// `new` or `bless`, no `.^`/`.!` modifier, not quoted, a type-object receiver, every
    /// argument named); this asks the rest of what the early form asks. A
    /// class with a BUILD or TWEAK declines (they bind from the Pairs), and a
    /// value the kernel's per-value checks refuse declines.
    ///
    /// The call site `site` keeps the class-level answers -- the lane's plan
    /// and the kernel for its keys -- while they provably hold
    /// (`runtime/ctor_kernel_site_memo.rs`), so a replay asks only the
    /// per-call questions.
    // Cost: O(a + n), a = arguments, n = attributes; the class-level checks
    // are one hash probe and O(a) key compares on a memo hit.
    pub(crate) fn try_ctor_lane_kv_at_site(
        &mut self,
        site: crate::runtime::SiteKey,
        class_sym: crate::symbol::Symbol,
        keys: &[crate::symbol::Symbol],
        values: &[Value],
        lazy: bool,
        bless: bool,
    ) -> Option<Result<Value, RuntimeError>> {
        if self.accessor_ref().get() {
            return None;
        }
        // Read before the latches `ctor_lane_kv_class` checks (the spec
        // gate's snapshot order).
        let spec_epoch = crate::spec_gate::snapshot_epoch();
        let write_generation = self.types.registry_write_generation();
        // The direct replay answers while the memo is borrowed in place.
        if let Some(memo) = self.caches.native_ctor_plan_cache.kv_site_ref(
            site,
            class_sym,
            keys,
            write_generation,
            spec_epoch,
        ) && (!lazy || memo.lazy_ok)
            && let Some(slots) = memo.direct.as_deref()
            && let Some(inv) =
                Self::run_ctor_kernel_direct(class_sym, &memo.plan, &memo.kernel, slots, values)
        {
            self.caches.ctor_lane_candidate = None;
            self.caches.plain_method_lane_candidate = None;
            self.dispatch.method_dispatch_pure = true;
            crate::vm::vm_stats::record_dispatch_entry_outcome("callmethodmut", "ctor-lane-kv");
            return Some(Ok(inv));
        }
        let memo = match self.caches.native_ctor_plan_cache.kv_site_hit(
            site,
            class_sym,
            keys,
            write_generation,
            spec_epoch,
        ) {
            Some(memo) => memo,
            None => {
                let plan = if bless {
                    self.bless_lane_kv_class(class_sym)?
                } else {
                    self.ctor_lane_kv_class(class_sym)?
                };
                let (kernel, order) = self.ctor_kernel_kv_lookup(class_sym, &plan, keys, values)?;
                // Neither the lookups above nor the kernel build write the
                // registry or set a folded latch; if one did, the memo is
                // simply never hit.
                let direct = kernel.direct_slots(&plan, &order, keys.len());
                let lazy_ok = crate::vm::vm_lazy_named_args::ctor_plan_runs_no_user_code(&plan)
                    && !self.types.buildplan_replaced_in_mro(class_sym);
                let memo = std::sync::Arc::new(crate::runtime::CtorKvSiteMemo {
                    direct,
                    lazy_ok,
                    class: class_sym,
                    keys: keys.into(),
                    write_generation,
                    spec_epoch,
                    plan,
                    kernel,
                    order,
                });
                self.caches
                    .native_ctor_plan_cache
                    .record_kv_site(site, std::sync::Arc::clone(&memo));
                memo
            }
        };
        if lazy && !memo.lazy_ok {
            return None;
        }
        if let Some(slots) = memo.direct.as_deref()
            && let Some(inv) =
                Self::run_ctor_kernel_direct(class_sym, &memo.plan, &memo.kernel, slots, values)
        {
            // What the gate a skipped `CallMethodMut` would have run clears.
            self.caches.ctor_lane_candidate = None;
            self.caches.plain_method_lane_candidate = None;
            self.dispatch.method_dispatch_pure = true;
            crate::vm::vm_stats::record_dispatch_entry_outcome("callmethodmut", "ctor-lane-kv");
            return Some(Ok(inv));
        }
        if !ctor_kv_values_plain(values) {
            return None;
        }
        self.caches.ctor_lane_candidate = None;
        self.caches.plain_method_lane_candidate = None;
        let result = self.run_ctor_kernel(
            class_sym,
            &memo.plan,
            &memo.kernel,
            &memo.order,
            crate::runtime::KernelArgs::Kv(keys, values),
        )?;
        self.dispatch.method_dispatch_pure = true;
        crate::vm::vm_stats::record_dispatch_entry_outcome("callmethodmut", "ctor-lane-kv");
        Some(result)
    }

    /// Whether the lane holds `class_sym` for the current registry generation
    /// and class shape: the plan it installed is still the class's plan.
    // Cost: O(1), two hash probes.
    pub(super) fn ctor_lane_hit(&mut self, class_sym: crate::symbol::Symbol) -> bool {
        self.ctor_lane_hit_plan(class_sym).is_some()
    }

    /// [`Self::ctor_lane_hit`], answering with the plan the lane holds.
    // Cost: O(1), two hash probes.
    pub(super) fn ctor_lane_hit_plan(
        &mut self,
        class_sym: crate::symbol::Symbol,
    ) -> Option<std::sync::Arc<crate::runtime::NativeCtorPlan>> {
        if self.caches.ctor_lane.is_empty() {
            return None;
        }
        self.refresh_method_caches_for_generation();
        let installed = self.caches.ctor_lane.get(&class_sym)?;
        let current = self.caches.native_ctor_plan_cache.get(&class_sym)?;
        std::sync::Arc::ptr_eq(installed, current).then(|| std::sync::Arc::clone(installed))
    }

    /// Record that the whole chain was inert for `class_sym`, for a dispatch
    /// the gate nominated ([`crate::runtime::resolution_caches::ResolutionCaches::ctor_lane_nominated`]) whose native default
    /// construction succeeded.
    // Cost: one plan fetch and the eligibility checks, once per class and
    // generation.
    pub(crate) fn install_ctor_lane(&mut self, class_sym: crate::symbol::Symbol) {
        self.caches.ctor_lane_candidate = None;
        let plan = self.native_ctor_plan(class_sym);
        // A class whose user `new` declined these arguments installs too: the
        // replay runs the same `try_native_default_construct`, which re-asks
        // whether the user `new` declines the replay's own arguments and
        // returns `None` (the whole chain) when one accepts them.
        if !(plan.eligible || plan.eligible_when_user_new_declines)
            || !plan.attrs_fully_known
            || !self.plain_method_lane_class_eligible(class_sym)
        {
            return;
        }
        self.caches.ctor_lane.insert(class_sym, plan);
    }
}

/// The class this dispatch is eligible to replay or install, or `None`
/// when the call shape is outside the lane.
///
/// Cheap and allocation-free: it runs on every `CallMethodMut`, including
/// the ones that will miss.
// Cost: O(a), a = number of arguments (the shape check), and O(1) for any
// method other than `new`.
pub(super) fn ctor_lane_key(
    target: &Value,
    args: &[Value],
    modifier: Option<&str>,
    quoted: bool,
    want_ref: bool,
    method_sym: crate::symbol::Symbol,
) -> Option<crate::symbol::Symbol> {
    if method_sym != crate::symbol::wk::new_method() || modifier.is_some() || quoted || want_ref {
        return None;
    }
    let ValueView::Package(class_sym) = target.view() else {
        return None;
    };
    let named_only = args.iter().all(|a| {
        a.is_string_pair_value()
            && matches!(a.view(), ValueView::Pair(_, v) if !v.is_junction_value())
    });
    named_only.then_some(class_sym)
}

/// Whether no value is one the Pair-free lane leaves to the general path
/// (a variable reference, a value that needs HLL-izing for a binding, a
/// Junction).
// Cost: O(a), a = values.
#[inline]
fn ctor_kv_values_plain(values: &[Value]) -> bool {
    !values.iter().any(|v| {
        // A built-in scalar (from the tag alone) is none of these.
        !v.is_builtin_scalar()
            && (v.is_varref() || v.needs_hllize_for_binding() || v.is_junction_value())
    })
}

impl crate::runtime::resolution_caches::ResolutionCaches {
    /// Whether this dispatch's gate nominated exactly `class_sym` for the
    /// lane. Asked where the chain reaches the native default constructor,
    /// before it runs: a BUILD/TWEAK body makes calls of its own, whose gates
    /// clear the candidate, and they are not part of the chain the memo
    /// proves.
    ///
    /// The candidate is cleared by every `CallMethodMut` gate, so a nested
    /// dispatch run from inside a probe cannot leave its own key behind for an
    /// outer call to install; and the equality check means an outer call can
    /// only ever install the class it was nominated with.
    // Cost: O(1).
    pub(crate) fn ctor_lane_nominated(&self, class_sym: crate::symbol::Symbol) -> bool {
        self.ctor_lane_candidate == Some((class_sym, crate::symbol::wk::new_method()))
    }
}
