//! The construction kernel: one memoized construction plan per (class shape,
//! named-argument key set), shared by `Class.new(named...)`'s native
//! default constructor and `self.bless(named...)` (#19399).
//!
//! Both constructors walk every attribute of the class on every call: per
//! attribute they ask whether a named argument provides it, which initializer
//! it has, whether it seeds or inits, whether it needs a type check or an
//! empty container, and then they look the arguments up by name. For a class
//! whose construction is plain, every one of those answers is a function of
//! the class shape and of the argument KEYS alone, so this module answers
//! them once and keeps the result in the class's [`NativeCtorPlan`]:
//!
//! - a **template** attribute map holding every attribute no argument
//!   provides, already seeded (type objects, literal defaults, memoized seed
//!   defaults), so a construction clones it instead of filling it;
//! - the attributes each instance gets a **fresh** `Array`/`Hash` for, empty
//!   or a copy of what a constant default (`has @.l = 1, 2`) builds;
//! - one **step per argument**: the slot its value goes to and how it is
//!   coerced, or nothing for a name that is not a buildable attribute.
//!
//! A construction then clones the template, writes the provided values,
//! makes the instance and runs the class's TWEAK steps exactly as the general
//! constructors do.
//!
//! # Why a replay cannot differ from the general path
//!
//! - **The class shape** is pinned by the plan: the kernels live in the
//!   `NativeCtorPlan`, which every class-shape mutation and registry
//!   generation bump drops.
//! - **The argument key set** is the memo key, compared exactly per call (in
//!   any order, as a `|%_` spread passes them in hash order); the
//!   values are not part of it, so every per-value decision is made per call
//!   *before anything is published* (`ctor_kernel_accept_value`, asked while
//!   filling the instance's private copy of the template, which a refusal
//!   drops unseen): a value the general path treats specially (`Nil`, a Proxy, a lazy or non-list
//!   aggregate, a value failing its attribute's type) declines the kernel and
//!   the general path runs on untouched arguments.
//! - **What the kernel cannot express** is refused when it is built
//!   ([`Interpreter::ctor_kernel_class_ok`] and the per-shape checks): a
//!   BUILD, a build override, an initializer that is not a literal, a
//!   container of literals or a memoized seed, a `where`/subset/smiley/`is Type`/`is default`/binding
//!   attribute, an aggregate of a type that is not a plain name, a required attribute the keys do not
//!   provide, a builtin base, a REPR, a user BUILDALL, alias attributes,
//!   attribute `does` mixins, a repeated key.

use super::*;
use super::ctor_kernel_args::ArgOrder;
use super::ctor_kernel_args::{KernelKeys, MAX_ARGS};
pub(crate) use super::ctor_kernel_args::KernelArgs;
use crate::value::AttrMap;

mod build;
mod fresh;
mod typed_stores;
use typed_stores::NativeKind;

/// Where one named argument of a kernel's key set goes.
#[derive(Clone, Copy)]
enum ArgStep {
    /// Not a buildable attribute of the class (dropped, as BUILDALL does).
    Skip,
    /// Stored into attribute `sym` (declared with `sigil`), once the value
    /// passes `check`.
    Store {
        attr_idx: u32,
        sym: Symbol,
        /// `sym`'s slot in the template's layout.
        slot: Option<u32>,
        sigil: char,
        check: StoreCheck,
    },
}

/// What a provided value must satisfy, per call, beyond being a plain value
/// for its sigil.
#[derive(Clone, Copy)]
struct StoreCheck {
    /// Match the attribute's nominal type.
    typed: bool,
    /// The instance type-check memo's type key for that type, read once when
    /// the kernel is built (`declared_type_memo_key`); `None` when the memo
    /// refuses it, and the per-call check builds its own key.
    memo: Option<(Symbol, bool)>,
    /// The attribute's definedness smiley: `Some(true)` for `:D` (a defined
    /// value), `Some(false)` for `:U` (a type object).
    definite: Option<bool>,
    /// A native `str`/`num`/`int` attribute: only a plain value of exactly
    /// the matching kind is stored here (as it is); any other value is the
    /// general path's to coerce or refuse.
    native: Option<NativeKind>,
    /// An `@`/`%` attribute with a nominal element type: the provided
    /// container is copied, checked and tagged as the general path does
    /// (`finalize_typed_container_attr`).
    elem_typed: bool,
}

/// An attribute no argument provides that each instance gets its own
/// container for.
struct FreshAttr {
    attr_idx: u32,
    sym: Symbol,
    sigil: char,
    /// `sym`'s slot in the template's layout.
    slot: Option<u32>,
    /// What the attribute's constant default builds, for each instance to
    /// copy; `None` for an attribute without a default (an empty container).
    contents: Option<Value>,
}

/// Whether `name` is a named argument `Match.new` builds the match from.
// Cost: O(1).
pub(super) fn is_match_argument(name: &str) -> bool {
    matches!(name, "orig" | "from" | "pos" | "to" | "list" | "hash" | "made")
}

/// A construction plan for one class shape and one named-argument key
/// set (see the module doc).
pub(crate) struct CtorKernel {
    /// One step per key of the key set this kernel is stored under in
    /// [`CtorKernels`], in that set's order.
    steps: Box<[ArgStep]>,
    /// Every attribute no argument provides, seeded.
    template: AttrMap,
    /// Attributes each instance gets its own container for.
    fresh: Box<[FreshAttr]>,
    /// `@`/`%` attributes with a nominal element type no argument provides:
    /// each instance's own container is finalized as the general path
    /// finalizes it (`finalize_typed_container_attr`).
    fresh_typed: Box<[FreshAttr]>,
}

impl CtorKernel {
    /// The layout every instance this kernel builds has (its template's),
    /// when the template has one and no undeclared attribute.
    // Cost: O(1).
    #[cfg(feature = "jit")]
    pub(crate) fn layout_id(&self) -> Option<u32> {
        if self.template.has_undeclared() {
            return None;
        }
        self.template.layout().map(|l| l.id())
    }

    /// For a Pair-free call whose argument `pos` carries key `order[pos]`
    /// (`n` arguments): the slot each argument goes to, when every argument
    /// is stored as it is for a built-in scalar -- a `$` attribute with no
    /// type, no smiley and no descriptor name, in a declared slot (see
    /// [`Interpreter::run_ctor_kernel_direct`]). `None` otherwise.
    // Cost: O(a), a = arguments.
    pub(crate) fn direct_slots(
        &self,
        plan: &NativeCtorPlan,
        order: &ArgOrder,
        n: usize,
    ) -> Option<Box<[u32]>> {
        if !self.fresh_typed.is_empty() {
            return None;
        }
        (0..n)
            .map(|pos| match *self.steps.get(*order.get(pos)? as usize)? {
                ArgStep::Store {
                    attr_idx,
                    slot: Some(slot),
                    sigil: '$',
                    check:
                        StoreCheck {
                            typed: false,
                            definite: None,
                            native: None,
                            elem_typed: false,
                            ..
                        },
                    ..
                } if plan.attr_descriptor_names[attr_idx as usize].is_none() => Some(slot),
                _ => None,
            })
            .collect()
    }
}

/// A class's kernels: the shapes seen so far, a refused shape included as
/// `None` so it is not re-analysed per call.
pub(crate) type CtorKernels = std::sync::Mutex<Vec<(KernelKeys, Option<Arc<CtorKernel>>)>>;

/// The most shapes one class keeps kernels for; a call site passing more
/// distinct key sets than this takes the general path for the rest.
const MAX_SHAPES: usize = 8;

impl Interpreter {
    /// Construct `class_name` from the named arguments `args` through its
    /// kernel, or `None` (nothing done) when the class or this call is outside
    /// what a kernel expresses. `plan` is the class's current plan.
    // Cost: O(a + n), a = arguments, n = attributes (the template clone);
    // building a kernel, once per class shape and key set, is O(a + n)
    // registry probes.
    pub(crate) fn try_ctor_kernel(
        &mut self,
        class_name: Symbol,
        plan: &Arc<NativeCtorPlan>,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        if !self.ctor_kernel_class_ok(class_name, plan) {
            return None;
        }
        self.try_ctor_kernel_args(class_name, plan, KernelArgs::Pairs(args))
    }

    // Cost: as `try_ctor_kernel`.
    fn try_ctor_kernel_args(
        &mut self,
        class_name: Symbol,
        plan: &Arc<NativeCtorPlan>,
        args: KernelArgs<'_>,
    ) -> Option<Result<Value, RuntimeError>> {
        debug_assert!(self.ctor_kernel_class_ok(class_name, plan));
        // An attribute `does`/container mixin is applied by the constructors
        // after the phases; a program declaring none (the common case) has
        // nothing to apply.
        {
            let registry = self.types.registry();
            if !registry.class_attribute_does_roles.is_empty()
                || !registry.class_attribute_container_mixins.is_empty()
            {
                return None;
            }
        }
        let mut order: ArgOrder = [0; MAX_ARGS];
        let kernel = self.ctor_kernel_for(class_name, plan, args, &mut order)?;
        self.run_ctor_kernel(class_name, plan, &kernel, &order, args)
    }

    /// The kernel and argument order a Pair-free call with `keys` takes for
    /// `class_name` (whose current plan is `plan`), for a call site to keep
    /// (`ctor_kernel_site_memo`). `None` where the Pair-free lane
    /// would decline whatever the values.
    // Cost: as `ctor_kernel_for`.
    pub(crate) fn ctor_kernel_kv_lookup(
        &mut self,
        class_name: Symbol,
        plan: &Arc<NativeCtorPlan>,
        keys: &[Symbol],
        values: &[Value],
    ) -> Option<(Arc<CtorKernel>, ArgOrder)> {
        if plan.has_build || plan.has_tweak || keys.len() != values.len() {
            return None;
        }
        {
            let registry = self.types.registry();
            if !registry.class_attribute_does_roles.is_empty()
                || !registry.class_attribute_container_mixins.is_empty()
            {
                return None;
            }
        }
        let mut order: ArgOrder = [0; MAX_ARGS];
        let kernel =
            self.ctor_kernel_for(class_name, plan, KernelArgs::Kv(keys, values), &mut order)?;
        Some((kernel, order))
    }

    /// Run `kernel` (found for `args`' key set, with `order` filled for it)
    /// on `args`: the instance, or `None` (nothing published) when a value
    /// is one the general path treats specially.
    // Cost: O(a + n), a = arguments, n = attributes (the template clone).
    pub(crate) fn run_ctor_kernel(
        &mut self,
        class_name: Symbol,
        plan: &NativeCtorPlan,
        kernel: &CtorKernel,
        order: &ArgOrder,
        args: KernelArgs<'_>,
    ) -> Option<Result<Value, RuntimeError>> {
        // One pass: each argument is checked and stored into the instance's
        // own copy of the template, which is dropped unpublished if a later
        // argument is refused (nothing outside it has been written).
        let mut attrs = kernel.template.clone();
        for pos in 0..args.len() {
            let ArgStep::Store {
                attr_idx,
                sym,
                slot,
                sigil,
                check,
            } = kernel.steps[order[pos] as usize]
            else {
                continue;
            };
            let mut stored =
                self.ctor_kernel_store_value(plan, args, pos, attr_idx, sigil, check)?;
            if let Some(name) = plan.attr_descriptor_names[attr_idx as usize].as_deref() {
                stored.stamp_descriptor_name(name);
            }
            match slot {
                Some(slot) => attrs.insert_at_slot(slot as usize, stored),
                None => attrs.insert(sym, stored),
            };
        }
        seed_fresh_attrs(plan, kernel, &mut attrs);
        self.seed_fresh_typed_attrs(plan, kernel, &mut attrs)?;
        let inv = Value::make_instance(class_name, attrs);
        if plan.has_tweak
            && let KernelArgs::Pairs(pairs) = args
        {
            match self.run_tweak_phase(class_name, &inv, pairs) {
                Ok(Ok(())) => {}
                // `fail` inside TWEAK: the Failure is the construction's result.
                Ok(Err(failure)) => return Some(Ok(failure)),
                Err(e) => return Some(Err(e)),
            }
        }
        Some(Ok(inv))
    }

    /// [`Self::run_ctor_kernel`] for a call site whose every argument the
    /// kernel stores as it is when the value is a built-in scalar
    /// (`direct_slots`, argument `pos` going to slot `slots[pos]`). `None`,
    /// with nothing published, when a value is not one: the caller then runs
    /// the general kernel on the same arguments.
    ///
    /// For an `Int`, `Num`, `Str`, `Bool`, `Rat`, `FatRat` or `Complex` the
    /// general store (`ctor_kernel_store_value`) answers the value itself for
    /// a `$` attribute with no type and no smiley, and stamps nothing on an
    /// attribute with no descriptor name; this is that store with the
    /// per-argument decisions taken once, when the slots were computed.
    // Cost: O(a + n), a = arguments, n = attributes (the template clone).
    pub(crate) fn run_ctor_kernel_direct(
        class_name: Symbol,
        plan: &NativeCtorPlan,
        kernel: &CtorKernel,
        slots: &[u32],
        values: &[Value],
    ) -> Option<Value> {
        if values.len() != slots.len() || !values.iter().all(Value::is_builtin_scalar) {
            return None;
        }
        // Nothing to store or seed (a bare `Class.new`): the template is the
        // object, cloned straight into its node.
        if values.is_empty() && kernel.fresh.is_empty() {
            return Some(Value::make_instance_from_template(class_name, &kernel.template));
        }
        let mut attrs = kernel.template.clone();
        for (&slot, value) in slots.iter().zip(values) {
            attrs.insert_at_slot(slot as usize, value.clone());
        }
        seed_fresh_attrs(plan, kernel, &mut attrs);
        Some(Value::make_instance(class_name, attrs))
    }


    /// What attribute `attr_idx` (declared with `sigil`; `check` asks the
    /// attribute's nominal type and definedness smiley) stores for argument
    /// `pos`: its value decontainerized, then itemized for a `$` attribute or
    /// coerced for an `@`/`%` one. `None` for a value the general path treats
    /// specially (a Proxy, `Nil`, a Seq or lazy list, a Junction, a
    /// non-container for an `@`/`%` attribute, a type or definedness
    /// mismatch).
    ///
    /// An `Int`, `Num`, `Str`, `Bool`, `Rat`, `FatRat` or `Complex` (read
    /// from the tag alone) is none of those, is no container, and is defined;
    /// a `$` store keeps it as it is (`itemize_scalar_store_value`'s identity
    /// arm). So such a value skips straight to the type checks.
    // Cost: O(1) plus the type check of a typed attribute.
    fn ctor_kernel_store_value(
        &mut self,
        plan: &NativeCtorPlan,
        args: KernelArgs<'_>,
        pos: usize,
        attr_idx: u32,
        sigil: char,
        check: StoreCheck,
    ) -> Option<Value> {
        let value = args.value(pos)?;
        if let Some(kind) = check.native {
            // A variable's container (`:$value`) stores what it holds.
            let value = if value.is_container_ref() && !value.is_proxy_value() {
                value.deref_container()
            } else {
                value
            };
            return kind.admits(&value).then_some(value);
        }
        if sigil == '$' && value.is_builtin_scalar() {
            if check.definite == Some(false) {
                return None;
            }
            return self.ctor_kernel_type_ok(plan, attr_idx, check, &value).then_some(value);
        }
        let value = value.deref_container();
        // The Proxy itself, or the cell of a variable bound to one.
        if value.is_proxy_value() {
            return None;
        }
        let plain = match sigil {
            // `Nil` resets the Scalar to its declared default, a lazy
            // list may need reifying: both are the general path's.
            '$' => {
                !value.is_nil()
                    && !value.is_seq_value()
                    && !value.is_lazy_list_value()
                    && !value.is_junction_value()
            }
            '@' => {
                matches!(value.view(), ValueView::Array(..))
                    && !super::attr_assignment_source::needs_attr_type(&value, '@')
            }
            // A `&` attribute stores the code object as given. Whether another
            // object is a Callable is the general path's to answer.
            '&' => matches!(value.view(), ValueView::Sub(_) | ValueView::Routine { .. }),
            _ => matches!(value.view(), ValueView::Hash(_)),
        };
        if !plain {
            return None;
        }
        // A definedness violation is the general path's error to raise.
        if check
            .definite
            .is_some_and(|want| crate::runtime::types::value_is_defined(&value) != want)
        {
            return None;
        }
        if !self.ctor_kernel_type_ok(plan, attr_idx, check, &value) {
            return None;
        }
        if check.elem_typed {
            let tc = plan.attr_constraints[attr_idx as usize].as_deref()?;
            let name = &plan.class_attrs[attr_idx as usize].name;
            // An array is copied here, a hash by the finalization.
            let value = if sigil == '@' {
                crate::runtime::methods_signature::coerce_provided_attr_value_by_sigil(value, '@')
            } else {
                value
            };
            // A failing element is the general path's error to raise.
            return self
                .finalize_typed_container_attr(
                    plan.class_attrs[attr_idx as usize].declaring_package,
                    name,
                    sigil,
                    tc,
                    value,
                )
                .ok()
                .inspect(Value::note_vivified);
        }
        Some(if sigil == '$' {
            Self::itemize_attr_store_value('$', value)
        } else {
            crate::runtime::methods_signature::coerce_provided_attr_value_by_sigil(value, sigil)
        })
    }

    /// Whether `value` matches attribute `attr_idx`'s nominal type, when
    /// `check` asks for one.
    // Cost: O(1) untyped; the type check otherwise.
    #[inline]
    fn ctor_kernel_type_ok(
        &mut self,
        plan: &NativeCtorPlan,
        attr_idx: u32,
        check: StoreCheck,
        value: &Value,
    ) -> bool {
        if !check.typed {
            return true;
        }
        let Some(tc) = plan.attr_constraints[attr_idx as usize].as_deref() else {
            return false;
        };
        match check.memo {
            // An error (a subset's `where` that throws) declines the kernel;
            // the general path raises it.
            Some(memo) => self.type_matches_keyed(tc, value, memo).unwrap_or(false),
            None => self.type_matches_value(tc, value),
        }
    }

    /// The kernel for `args`' key set, built on first use, with `order`
    /// filled for it. `None` for a key set the kernel cannot express
    /// (remembered), or once the class holds [`MAX_SHAPES`] key sets.
    // Cost: O(s * a) to find, s = shapes kept (at most `MAX_SHAPES`), a =
    // arguments; a build is once per shape.
    fn ctor_kernel_for(
        &mut self,
        class_name: Symbol,
        plan: &Arc<NativeCtorPlan>,
        args: KernelArgs<'_>,
        order: &mut ArgOrder,
    ) -> Option<Arc<CtorKernel>> {
        {
            let kernels = plan.ctor_kernels.lock().unwrap_or_else(|e| e.into_inner());
            if let Some((_, k)) = kernels
                .iter()
                .find(|(keys, _)| keys.match_args(args, order))
            {
                return k.clone();
            }
            if kernels.len() >= MAX_SHAPES {
                return None;
            }
        }
        let keys = KernelKeys::of(args)?;
        // A repeated key, or more than the kernel covers, never matches.
        if !keys.match_args(args, order) {
            return None;
        }
        let built = self
            .build_ctor_kernel(class_name, plan, keys.names())
            .map(Arc::new);
        plan.ctor_kernels
            .lock()
            .unwrap_or_else(|e| e.into_inner())
            .push((keys, built.clone()));
        built
    }

}

/// Give a new instance's attribute map its own container for every attribute
/// no argument provides that starts with an untyped one.
// Cost: O(f + e), f = such attributes, e = elements of their defaults.
fn seed_fresh_attrs(plan: &NativeCtorPlan, kernel: &CtorKernel, attrs: &mut AttrMap) {
    for fresh in kernel.fresh.iter() {
        let mut own = fresh.container();
        if let Some(name) = plan.attr_descriptor_names[fresh.attr_idx as usize].as_deref() {
            own.stamp_descriptor_name(name);
        }
        fresh.store(attrs, own);
    }
}
