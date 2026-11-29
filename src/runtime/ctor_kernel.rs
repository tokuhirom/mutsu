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
//! - the attributes each instance gets a **fresh** empty `Array`/`Hash` for;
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
//!   BUILD, a build override, an initializer that is not a literal or a
//!   memoized seed, a `where`/subset/smiley/`is Type`/`is default`/binding
//!   attribute, a typed aggregate, a required attribute the keys do not
//!   provide, a builtin base, a REPR, a user BUILDALL, alias attributes,
//!   attribute `does` mixins, a repeated key.

use super::*;
use crate::value::AttrMap;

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
    /// The attribute's definedness smiley: `Some(true)` for `:D` (a defined
    /// value), `Some(false)` for `:U` (a type object).
    definite: Option<bool>,
}

/// An attribute no argument provides that each instance gets its own empty
/// container for: attribute index, key, sigil, and slot in the template's
/// layout.
type FreshAttr = (u32, Symbol, char, Option<u32>);

/// A construction plan for one class shape and one named-argument key
/// set (see the module doc).
pub(crate) struct CtorKernel {
    /// One step per key of the key set this kernel is stored under in
    /// [`CtorKernels`], in that set's order.
    steps: Box<[ArgStep]>,
    /// Every attribute no argument provides, seeded.
    template: AttrMap,
    /// Attributes each instance gets its own empty container for.
    fresh: Box<[FreshAttr]>,
}

/// A class's kernels: the shapes seen so far, a refused shape included as
/// `None` so it is not re-analysed per call.
pub(crate) type CtorKernels = std::sync::Mutex<Vec<(Box<[Box<str>]>, Option<Arc<CtorKernel>>)>>;

/// The most shapes one class keeps kernels for; a call site passing more
/// distinct key sets than this takes the general path for the rest.
const MAX_SHAPES: usize = 8;

/// The most named arguments a kernel covers.
const MAX_ARGS: usize = 32;

/// For each argument of a call, the index of its key in a kernel's key set.
type ArgOrder = [u8; MAX_ARGS];

/// A construction's named arguments: the call's `Pair`s, or (for a call
/// site that passes them without building Pairs) parallel key and value
/// slices.
#[derive(Clone, Copy)]
pub(crate) enum KernelArgs<'a> {
    Pairs(&'a [Value]),
    Kv(&'a [Symbol], &'a [Value]),
}

impl KernelArgs<'_> {
    // Cost: O(1).
    fn len(&self) -> usize {
        match self {
            Self::Pairs(args) => args.len(),
            Self::Kv(keys, _) => keys.len(),
        }
    }

    /// The index in `keys` of argument `pos`'s key.
    // Cost: O(k), k = keys (short string compares).
    fn key_index(&self, pos: usize, keys: &[Box<str>]) -> Option<usize> {
        match self {
            Self::Pairs(args) => {
                let ValueView::Pair(key, _) = args.get(pos)?.view() else {
                    return None;
                };
                let key = key.as_str();
                keys.iter().position(|k| &**k == key)
            }
            Self::Kv(names, _) => {
                let key = names.get(pos)?.as_str();
                keys.iter().position(|k| &**k == key)
            }
        }
    }

    /// Argument `pos`'s key, owned.
    // Cost: O(l), l = the key's length.
    fn key_owned(&self, pos: usize) -> Option<Box<str>> {
        match self {
            Self::Pairs(args) => match args.get(pos)?.view() {
                ValueView::Pair(key, _) => Some(Box::from(key.as_str())),
                _ => None,
            },
            Self::Kv(names, _) => Some(Box::from(names.get(pos)?.as_str())),
        }
    }

    /// Argument `pos`'s value (the Pair's value half).
    // Cost: O(1), a refcount bump.
    fn value(&self, pos: usize) -> Option<Value> {
        match self {
            Self::Pairs(args) => match args.get(pos)?.view() {
                ValueView::Pair(_, value) => Some(value.clone()),
                _ => None,
            },
            Self::Kv(_, values) => values.get(pos).cloned(),
        }
    }
}

impl CtorKernel {
    /// Whether `args` carry exactly the key set `keys` (in any order: a
    /// `|%_` spread hands them over in hash order, which differs per call),
    /// recording in `order` which key each argument is. A repeated argument
    /// key never matches.
    // Cost: O(a * k), a = arguments, k = keys (short string compares; both
    // are a constructor call's handful).
    fn match_keys(keys: &[Box<str>], args: KernelArgs<'_>, order: &mut ArgOrder) -> bool {
        if keys.len() != args.len() || args.len() > MAX_ARGS {
            return false;
        }
        let mut seen: u32 = 0;
        for (pos, slot) in order.iter_mut().enumerate().take(args.len()) {
            let Some(k) = args.key_index(pos, keys) else {
                return false;
            };
            if seen & (1 << k) != 0 {
                return false;
            }
            seen |= 1 << k;
            *slot = k as u8;
        }
        true
    }
}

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
        self.try_ctor_kernel_args(class_name, plan, KernelArgs::Pairs(args))
    }

    /// [`Self::try_ctor_kernel`] for named arguments passed as parallel key
    /// and value slices, with no Pairs built. A BUILD or TWEAK binds from the
    /// Pairs, so a class with either declines.
    // Cost: as `try_ctor_kernel`.
    pub(crate) fn try_ctor_kernel_kv(
        &mut self,
        class_name: Symbol,
        plan: &Arc<NativeCtorPlan>,
        keys: &[Symbol],
        values: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        if plan.has_build || plan.has_tweak || keys.len() != values.len() {
            return None;
        }
        self.try_ctor_kernel_args(class_name, plan, KernelArgs::Kv(keys, values))
    }

    // Cost: as `try_ctor_kernel`.
    fn try_ctor_kernel_args(
        &mut self,
        class_name: Symbol,
        plan: &Arc<NativeCtorPlan>,
        args: KernelArgs<'_>,
    ) -> Option<Result<Value, RuntimeError>> {
        if args.len() == 0 || !self.ctor_kernel_class_ok(class_name, plan) {
            return None;
        }
        // An attribute `does`/container mixin is applied by the constructors
        // after the phases; a program declaring none (the common case) has
        // nothing to apply.
        {
            let registry = self.registry();
            if !registry.class_attribute_does_roles.is_empty()
                || !registry.class_attribute_container_mixins.is_empty()
            {
                return None;
            }
        }
        let mut order: ArgOrder = [0; MAX_ARGS];
        let kernel = self.ctor_kernel_for(class_name, plan, args, &mut order)?;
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
            let value = self.ctor_kernel_accept_value(plan, args, pos, attr_idx, sigil, check)?;
            let mut stored = if sigil == '$' {
                Self::itemize_attr_store_value('$', value)
            } else {
                Self::coerce_provided_attr_value_by_sigil(value, sigil)
            };
            if let Some(name) = plan.attr_descriptor_names[attr_idx as usize].as_deref() {
                stored.stamp_descriptor_name(name);
            }
            match slot {
                Some(slot) => attrs.insert_at_slot(slot as usize, stored),
                None => attrs.insert(sym, stored),
            };
        }
        for &(attr_idx, sym, sigil, slot) in kernel.fresh.iter() {
            let mut empty = if sigil == '@' {
                Value::real_array(Vec::new())
            } else {
                Value::hash(crate::value::ValueMap::default())
            };
            if let Some(name) = plan.attr_descriptor_names[attr_idx as usize].as_deref() {
                empty.stamp_descriptor_name(name);
            }
            match slot {
                Some(slot) => attrs.insert_seed_at_slot(slot as usize, empty),
                None => attrs.insert_seed(sym, empty),
            }
        }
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

    /// Argument `pos`'s value, decontainerized, when the kernel may store it
    /// into attribute `attr_idx` (declared with `sigil`; `check` asks the
    /// attribute's nominal type and definedness smiley): a value the general
    /// path treats specially (a Proxy, `Nil`, a Seq or lazy list, a Junction, a
    /// non-container for an `@`/`%` attribute, a type or definedness
    /// mismatch) is `None`.
    // Cost: O(1) plus the type check of a typed attribute.
    fn ctor_kernel_accept_value(
        &mut self,
        plan: &NativeCtorPlan,
        args: KernelArgs<'_>,
        pos: usize,
        attr_idx: u32,
        sigil: char,
        check: StoreCheck,
    ) -> Option<Value> {
        let value = args.value(pos)?;
        if value.is_proxy_value() {
            return None;
        }
        let value = value.deref_container();
        let plain = match sigil {
            // `Nil` resets the Scalar to its declared default, a lazy
            // list may need reifying: both are the general path's.
            '$' => {
                !value.is_nil()
                    && !value.is_seq_value()
                    && !value.is_lazy_list_value()
                    && !value.is_junction_value()
            }
            '@' => matches!(value.view(), ValueView::Array(..)),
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
        if check.typed {
            let tc = plan.attr_constraints[attr_idx as usize].as_deref()?;
            if !self.type_matches_value(tc, &value) {
                return None;
            }
        }
        Some(value)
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
                .find(|(keys, _)| CtorKernel::match_keys(keys, args, order))
            {
                return k.clone();
            }
            if kernels.len() >= MAX_SHAPES {
                return None;
            }
        }
        let keys: Box<[Box<str>]> = (0..args.len())
            .map(|pos| args.key_owned(pos))
            .collect::<Option<_>>()?;
        // A repeated key, or more than the kernel covers, never matches.
        if !CtorKernel::match_keys(&keys, args, order) {
            return None;
        }
        let built = self.build_ctor_kernel(class_name, plan, &keys).map(Arc::new);
        plan.ctor_kernels
            .lock()
            .unwrap_or_else(|e| e.into_inner())
            .push((keys, built.clone()));
        built
    }

    /// Build the kernel for one key set, or `None` when an attribute or
    /// argument needs something the kernel does not express.
    // Cost: O(a + n) plus a registry probe per typed attribute, once per shape.
    /// `sym`'s slot in the layout a kernel's template uses.
    // Cost: O(1).
    fn kernel_slot(plan: &NativeCtorPlan, sym: Symbol) -> Option<u32> {
        plan.layout
            .slot_of(sym)
            .and_then(|slot| u32::try_from(slot).ok())
    }

    fn build_ctor_kernel(
        &mut self,
        class_name: Symbol,
        plan: &NativeCtorPlan,
        keys: &[Box<str>],
    ) -> Option<CtorKernel> {
        let cn = class_name.as_str();
        let n = plan.class_attrs.len();
        let mut provided = vec![false; n];
        let mut steps = Vec::with_capacity(keys.len());
        // Definedness smileys (`Str:D $.x`): checked per call for a provided
        // value, and once here for an unprovided attribute's seed.
        let smileys = self.plan_smiley_rules(cn, plan);
        let definite_of = |attr: &crate::runtime::ClassAttributeDef| {
            smileys
                .smileys
                .iter()
                .find(|(name, _, _)| *name == attr.name)
                .and_then(|(_, smiley, _)| match smiley.as_str() {
                    "D" => Some(true),
                    "U" => Some(false),
                    _ => None,
                })
        };
        for (pos, key) in keys.iter().enumerate() {
            // `bless(*%attrinit)` keeps the last of a repeated name; the
            // kernel does not model that.
            if keys[..pos].contains(key) {
                return None;
            }
            let Some(i) = plan
                .attr_index
                .get(&**key)
                .map(|&i| i as usize)
                .filter(|&i| plan.attr_buildable[i])
            else {
                steps.push(ArgStep::Skip);
                continue;
            };
            let attr = &plan.class_attrs[i];
            let typed = match plan.attr_constraints[i].as_deref() {
                None => false,
                Some(_) if attr.sigil != '$' => return None,
                Some(tc)
                    if Self::native_scalar_default(tc).is_some()
                        || crate::runtime::types::is_coercion_constraint(tc)
                        || Self::is_native_coercion_ctor_constraint(tc)
                        || tc.contains(['[', ':', '(']) =>
                {
                    return None;
                }
                Some(_) => true,
            };
            if !typed && self.attr_store_has_constraint(cn, &attr.name) {
                return None;
            }
            // A smiley on an `@`/`%` attribute constrains its elements: the
            // general path's.
            let definite = definite_of(attr);
            if definite.is_some() && attr.sigil != '$' {
                return None;
            }
            provided[i] = true;
            steps.push(ArgStep::Store {
                attr_idx: i as u32,
                sym: plan.attr_syms[i],
                slot: Self::kernel_slot(plan, plan.attr_syms[i]),
                sigil: attr.sigil,
                check: StoreCheck { typed, definite },
            });
        }
        let mut template = AttrMap::with_layout(plan.layout.clone());
        let mut fresh = Vec::new();
        for (i, (attr, &sym)) in plan.class_attrs.iter().zip(plan.attr_syms.iter()).enumerate() {
            if provided[i] {
                continue;
            }
            if attr.is_required.is_some() {
                return None;
            }
            match &attr.default {
                None if attr.sigil == '@' || attr.sigil == '%' => {
                    if plan.attr_constraints[i].is_some() {
                        return None;
                    }
                    fresh.push((i as u32, sym, attr.sigil, Self::kernel_slot(plan, sym)));
                }
                None => {
                    let seed = match plan.attr_seeds[i] {
                        AttrSeed::NativeInt => Value::int(0),
                        AttrSeed::NativeNum => Value::num(0.0),
                        AttrSeed::NativeStr => Value::str(String::new()),
                        AttrSeed::TypeObject(t) => Value::package(t),
                        AttrSeed::Container => return None,
                    };
                    template.insert_seed(sym, Self::itemize_attr_store_value(attr.sigil, seed));
                }
                Some(_) if attr.sigil != '$' => return None,
                Some(_) if attr.default_is_seed => {
                    let seed = plan.seed_defaults.get(i)?.get()?.clone();
                    let seed = Self::coerce_attr_value_by_sigil(seed, '$');
                    template.insert_seed(sym, Self::itemize_attr_store_value('$', seed));
                }
                Some(arg) => {
                    let lit = self.decl_arg_constant(arg)?.clone();
                    if lit.is_nil() || !lit.is_inert_scalar_store_payload() {
                        return None;
                    }
                    let val = Self::coerce_attr_value_by_sigil(lit, '$');
                    template.insert(sym, Self::itemize_attr_store_value('$', val));
                }
            }
        }
        // An unprovided attribute's seed that violates its smiley is the
        // general path's error, raised on every such construction.
        for (i, (attr, &sym)) in plan.class_attrs.iter().zip(plan.attr_syms.iter()).enumerate() {
            if provided[i] {
                continue;
            }
            if let Some(want) = definite_of(attr) {
                let seed = template.get(sym)?;
                if attr.sigil != '$' || crate::runtime::types::value_is_defined(seed) != want {
                    return None;
                }
            }
        }
        Some(CtorKernel {
            steps: steps.into_boxed_slice(),
            template,
            fresh: fresh.into_boxed_slice(),
        })
    }

}
