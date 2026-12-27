//! How a `$`-sigiled parameter holds the value bound to it.
//!
//! Rakudo's binder (`lower_signature` in `Perl6/Actions.nqp`) gives a plain,
//! non-`is copy` `$` parameter a read-only Scalar wrapper only when its
//! nominal type could be Iterable (`nqp::istype($nomtype, Iterable) ||
//! nqp::istype(Iterable, $nomtype)`); otherwise the value "can't flatten" and
//! is bound decontainerized. `is raw` / `is rw` / sigilless parameters bind
//! the argument as passed. The three answers are [`ScalarParamBind`]:
//!
//! ```text
//! sub a($x)            { my @a = $x; @a.elems }   a([1,2]) -> 1  (Itemize)
//! sub b(Positional $x) { my @a = $x; @a.elems }   b([1,2]) -> 2  (Decont)
//! sub c($x is raw)     { my @a = $x; @a.elems }   c([1,2]) -> 2,
//!                                            c(my $s = [1,2]) -> 1  (Keep)
//! ```
//!
//! The binder applies the mode to the value; the compiler reads the same mode
//! (via [`crate::vm::vm_scalar_param_bind::scalar_param_bind`]) to know that `@a = $x` must not
//! re-itemize a Keep/Decont parameter by its `$` sigil alone.

use super::*;
pub(crate) use crate::param_bind_shape::{
    ScalarParamBind, nominal_base, nominal_type_skips_item_wrap,
};

impl Interpreter {
    /// Apply `pd`'s [`ScalarParamBind`] to an argument bound to it.
    ///
    /// An itemizing bind flips only the container kind over the same backing
    /// Gc, so in-place mutation through the param still reaches the caller's
    /// data; a decontainerizing one strips it the same way.
    ///
    /// An *invocant* parameter is exempt: `self` is bound raw, so
    /// `<a b c>.&(method (List:D:) { self.raku })` reports `("a", "b", "c")`,
    /// not the itemized `$("a", "b", "c")`.
    // Cost: O(1) (a trait scan of the declaration; the value flip shares its Gc).
    #[inline]
    pub(crate) fn itemize_plain_scalar_param(
        &self,
        pd: &crate::ast::ParamDef,
        val: Value,
    ) -> Value {
        apply_scalar_param_bind(self.resolve_param_bind(scalar_param_bind(pd), pd), val)
    }

    /// [`Self::itemize_plain_scalar_param`] for an argument the compiled
    /// method fast binders bind to parameter `idx` of `method_def`: a plain
    /// `$` parameter holds a List argument as one item (`method m($k) {
    /// %h{$k} }` stores one key, not a slice), as the sub binders' parameters
    /// do. The bind mode comes from the method's memoized
    /// [`crate::runtime::MethodDef::param_binds`], so the declaration-only
    /// derivation runs once per method, not per call (#20298). A parameter the
    /// binder has no declaration for binds the argument as passed.
    // Cost: O(1) after the method's first bind.
    #[inline]
    pub(super) fn itemize_method_param(
        &self,
        method_def: &crate::runtime::MethodDef,
        idx: usize,
        val: Value,
    ) -> Value {
        match method_def.param_defs.get(idx) {
            Some(pd) => {
                let mode = method_def.param_binds()[idx];
                let nominal = method_def.param_nominal_syms()[idx];
                apply_scalar_param_bind(self.resolve_param_bind_sym(mode, pd, nominal), val)
            }
            None => val,
        }
    }

    /// [`Self::itemize_plain_scalar_param`] for a parameter of a compiled
    /// routine, answered from the precomputed `param_itemize_on_bind` mode.
    /// An index past the end means the chunk never ran the precompute (a
    /// hand-built one), which falls back to deriving the answer per bind.
    // Cost: O(1).
    #[inline]
    pub(crate) fn bind_itemize_param(
        &self,
        cf: &crate::opcode::CompiledFunction,
        param_idx: usize,
        val: Value,
    ) -> Value {
        match cf.param_itemize_on_bind.get(param_idx) {
            // A plain user type the registration interned (ADR-22584).
            Some(&ScalarParamBind::Nominal)
                if let Some(&crate::opcode::FastParamCheck::Nominal { name_sym }) =
                    cf.param_fast_types.get(param_idx) =>
            {
                let mode = if self.user_type_skips_item_wrap_sym(name_sym) {
                    ScalarParamBind::Decont
                } else {
                    ScalarParamBind::Itemize
                };
                apply_scalar_param_bind(mode, val)
            }
            Some(&ScalarParamBind::Nominal) => apply_scalar_param_bind(
                self.resolve_param_bind(ScalarParamBind::Nominal, &cf.param_defs[param_idx]),
                val,
            ),
            Some(mode) => apply_scalar_param_bind(*mode, val),
            None => self.itemize_plain_scalar_param(&cf.param_defs[param_idx], val),
        }
    }

    /// The readonly kind of parameter `param_idx` of a compiled routine, from
    /// its precomputed bind mode (see [`crate::vm::vm_scalar_param_bind::readonly_kind_for_bind`]).
    // Cost: O(1) (the per-declaration derivation for a chunk without the
    // precompute).
    #[inline]
    pub(crate) fn compiled_param_readonly_kind(
        &self,
        cf: &crate::opcode::CompiledFunction,
        param_idx: usize,
    ) -> crate::ast::ReadonlyKind {
        let Some(pd) = cf.param_defs.get(param_idx) else {
            return crate::ast::ReadonlyKind::Alias;
        };
        let mode = match cf.param_itemize_on_bind.get(param_idx) {
            Some(mode) => *mode,
            None => scalar_param_bind(pd),
        };
        readonly_kind_for_bind(self.resolve_param_bind(mode, pd))
    }

    /// `mode`, the bind mode of parameter `pd`, with a user nominal type
    /// ([`ScalarParamBind::Nominal`]) resolved against the type registry:
    /// `Decont` when the type does not relate to `Iterable`, `Itemize` when it
    /// does or is not registered (yet). Any other mode is returned as is.
    // Cost: O(1) for a mode that needs no resolution; otherwise the memoized
    // `class_does_role` probe, once per subset link.
    #[inline]
    pub(crate) fn resolve_param_bind(
        &self,
        mode: ScalarParamBind,
        pd: &crate::ast::ParamDef,
    ) -> ScalarParamBind {
        self.resolve_param_bind_sym(mode, pd, None)
    }

    /// [`Self::resolve_param_bind`] with the parameter's nominal type already
    /// interned (`MethodDef::param_nominal_syms`), when the caller has it:
    /// the registry is asked by symbol, with no lookup of the type's text.
    // Cost: O(1) for a mode that needs no resolution; otherwise the memoized
    // `class_does_role` probe, once per subset link.
    #[inline]
    pub(crate) fn resolve_param_bind_sym(
        &self,
        mode: ScalarParamBind,
        pd: &crate::ast::ParamDef,
        nominal: Option<crate::symbol::Symbol>,
    ) -> ScalarParamBind {
        if mode != ScalarParamBind::Nominal {
            return mode;
        }
        if let Some(sym) = nominal {
            return if self.user_type_skips_item_wrap_sym(sym) {
                ScalarParamBind::Decont
            } else {
                ScalarParamBind::Itemize
            };
        }
        match pd.type_constraint.as_deref() {
            Some(tc) if self.user_type_skips_item_wrap(nominal_base(tc)) => ScalarParamBind::Decont,
            _ => ScalarParamBind::Itemize,
        }
    }

    /// [`crate::opcode::OpCode::ForNominalParam`]'s handler.
    // Cost: O(1) once memoized for the current registry generation;
    // otherwise O(d) role probes, d = subset nesting depth.
    pub(super) fn exec_for_nominal_param_op(&mut self, code: &CompiledCode, type_idx: u32) {
        if !self.user_type_skips_item_wrap_sym(code.const_sym(type_idx)) {
            return;
        }
        let bare = match self.stack.last().map(Value::view) {
            Some(ValueView::Array(items, _)) if items.len() == 1 => {
                items[0].deref_container().deitemize_for_sigil_bind()
            }
            _ => return,
        };
        self.stack.pop();
        self.stack.push(bare);
    }

    /// Whether the user type `name` (a class, role or subset) binds a `$`
    /// parameter without the read-only Scalar: it is registered and does not
    /// compose `Iterable`. A subset answers for its refinee. Rakudo decides
    /// the same at compile time, from `nqp::istype($nomtype, Iterable)` (no
    /// user type is a supertype of `Iterable`).
    // Cost: O(1) once memoized for the current registry generation;
    // otherwise O(d) role probes, d = subset nesting depth.
    pub(crate) fn user_type_skips_item_wrap(&self, name: &str) -> bool {
        let sym = crate::symbol::Symbol::lookup(name)
            .unwrap_or_else(|| crate::symbol::Symbol::intern(name));
        self.user_type_skips_item_wrap_sym(sym)
    }

    /// [`Self::user_type_skips_item_wrap`] for a name already interned (a
    /// [`crate::opcode::FastParamCheck::Nominal`] parameter's `name_sym`):
    /// a memo hit hashes no string.
    // Cost: O(1) once memoized for the current registry generation;
    // otherwise O(d) role probes, d = subset nesting depth.
    pub(crate) fn user_type_skips_item_wrap_sym(&self, sym: crate::symbol::Symbol) -> bool {
        let generation = self.types.registry_write_generation();
        {
            let mut memo = self.types.nominal_bind_memo.borrow_mut();
            if memo.generation != Some(generation) {
                memo.answers.clear();
                memo.generation = Some(generation);
            } else if let Some(hit) = memo.answers.get(&sym) {
                return *hit;
            }
        }
        let answer = self.user_type_skips_item_wrap_uncached(sym.as_str());
        if self.types.registry_write_generation() == generation {
            self.types
                .nominal_bind_memo
                .borrow_mut()
                .answers
                .insert(sym, answer);
        }
        answer
    }

    // Cost: O(d) role probes, d = subset nesting depth.
    fn user_type_skips_item_wrap_uncached(&self, name: &str) -> bool {
        // `CORE::C` pins the `C` registered under the plain name.
        let mut name = name.strip_prefix("CORE::").unwrap_or(name).to_string();
        // A subset chain cannot be longer than the registry; the bound only
        // stops a cyclic `subset A of B; subset B of A` from looping.
        for _ in 0..64 {
            let base = self
                .types
                .registry()
                .subsets
                .get(name.as_str())
                .map(|def| def.base.clone());
            match base {
                Some(base) => {
                    let base = nominal_base(&base).to_string();
                    if let Some(answer) = nominal_type_skips_item_wrap(&base) {
                        return answer;
                    }
                    name = base;
                }
                None => {
                    return self.has_type_direct(&name) && !self.class_does_role(&name, "Iterable");
                }
            }
        }
        false
    }
}

/// What a read-only `$` parameter binds of `argument`: the value its container
/// holds now. rakudo binds a fresh read-only container, so a later write to the
/// argument's own does not show in the parameter (#17094, #20099). The itemized
/// cell of an `@`- or `%`-sourced argument is kept, as is a cell over a `Proxy`.
// Cost: O(1).
#[inline]
pub(crate) fn bound_argument_value(argument: Value) -> Value {
    if !argument.is_container_ref() {
        return argument;
    }
    let held = argument.deref_container();
    let shared_aggregate = argument.container_ref_is_itemized()
        && matches!(held.view(), ValueView::Array(..) | ValueView::Hash(_));
    if shared_aggregate || held.is_container_ref() || held.is_proxy_value() {
        argument
    } else {
        held
    }
}

#[inline]
pub(crate) fn apply_scalar_param_bind(mode: ScalarParamBind, val: Value) -> Value {
    // Binding a Raku parameter hllizes a raw collection or BOOT scalar box
    // argument (ADR-12666, #12881). A container (`is rw`, `\v` of a
    // variable) keeps what it holds.
    let val = if val.needs_hllize_for_binding() {
        val.hllize_for_binding()
    } else {
        val
    };
    match mode {
        ScalarParamBind::Itemize | ScalarParamBind::Nominal if val.is_container_ref() => {
            crate::runtime::Interpreter::itemize_scalar_store_value(bound_argument_value(val))
        }
        // An unresolved user nominal type keeps the wrap.
        ScalarParamBind::Itemize | ScalarParamBind::ItemizeInPlace | ScalarParamBind::Nominal => {
            crate::runtime::Interpreter::itemize_scalar_store_value(val)
        }
        ScalarParamBind::Copy => {
            crate::runtime::Interpreter::assigned_scalar_value(bound_argument_value(val))
        }
        ScalarParamBind::Keep => val,
        ScalarParamBind::Decont if !val.is_container_ref() => val.deitemize_for_sigil_bind(),
        ScalarParamBind::Decont => match val.view() {
            // The `@`-sourced container share (`binding_signature.rs`)
            // boxes the argument in an itemized cell so in-body mutation
            // reaches the caller; keep the shared cell, drop the item flag.
            ValueView::ContainerRef(cell) if val.container_ref_is_itemized() => {
                Value::container_ref(cell.clone())
            }
            _ => val.deitemize_for_sigil_bind(),
        },
    }
}

/// The readonly kind a non-writable `$` parameter bound with `mode` is
/// marked with. A decontainerizing bind leaves the parameter no container
/// of its own, so `.VAR` answers the value and an assignment is "Cannot
/// assign to an immutable value", as for `my $b := 1` (#20128). Any other
/// is a read-only alias of a Scalar.
// Cost: O(1).
#[inline]
pub(crate) fn readonly_kind_for_bind(mode: ScalarParamBind) -> crate::ast::ReadonlyKind {
    match mode {
        ScalarParamBind::Decont => crate::ast::ReadonlyKind::Immutable,
        ScalarParamBind::Itemize
        | ScalarParamBind::ItemizeInPlace
        | ScalarParamBind::Copy
        | ScalarParamBind::Keep
        | ScalarParamBind::Nominal => crate::ast::ReadonlyKind::Alias,
    }
}

/// The [`ScalarParamBind`] of a parameter declaration.
///
/// Depends only on the declaration -- its sigil, traits, name and nominal
/// type -- never on the argument. A routine's signature is fixed, so
/// `CompiledFunction::param_itemize_on_bind` settles it once at
/// registration time; this is the definition that precompute (and the
/// compiler's `@a = $x` itemization) uses, kept here so they never drift.
// Cost: O(t + len(tc)), t = the parameter's trait count, tc = its type
// constraint's spelling.
pub(crate) fn scalar_param_bind(pd: &crate::ast::ParamDef) -> ScalarParamBind {
    crate::param_bind_shape::scalar_param_bind(pd)
}
