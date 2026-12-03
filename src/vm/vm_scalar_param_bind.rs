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
//! (via [`Interpreter::scalar_param_bind`]) to know that `@a = $x` must not
//! re-itemize a Keep/Decont parameter by its `$` sigil alone.

use super::*;

/// What binding a parameter does to the incoming value's itemization.
#[derive(Clone, Copy, Debug, PartialEq, Eq, bincode::Encode, bincode::Decode)]
#[bincode(decode_context = "crate::precomp_codec::DecodeCtx")]
pub(crate) enum ScalarParamBind {
    /// A plain `$` parameter: the value is put in a (read-only) Scalar, so an
    /// Array/List/Hash argument is ONE item in list context.
    Itemize,
    /// Bound as passed: `@`/`%`/`&`, sigilless, `is raw` / `is rw`, invocants.
    Keep,
    /// A `$` parameter whose nominal type cannot be Iterable-related
    /// (`Positional $x`): the argument is decontainerized, so even an
    /// itemized `$[1, 2]` flattens.
    Decont,
}

/// The value a read-only `Alias` binding cell holds (a parameter returned
/// bare, `OpCode::ReadonlyParamCell`), or `None` for any other value. Such a
/// cell refuses every store, so reading it once at bind time and reading it
/// at every use see the same value.
// Cost: O(1).
#[inline]
fn readonly_cell_value(val: &Value) -> Option<Value> {
    match val.view() {
        ValueView::ContainerRef(cell)
            if cell.readonly_kind() == Some(crate::ast::ReadonlyKind::Alias) =>
        {
            Some(cell.load())
        }
        _ => None,
    }
}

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
    pub(crate) fn itemize_plain_scalar_param(pd: &crate::ast::ParamDef, val: Value) -> Value {
        Self::apply_scalar_param_bind(Self::scalar_param_bind(pd), val)
    }

    /// [`Self::itemize_plain_scalar_param`] for a positional argument the
    /// compiled method fast binder takes: a plain `$` parameter holds a List
    /// argument as one item (`method m($k) { %h{$k} }` stores one key, not a
    /// slice), as the sub binders' parameters do. A parameter the binder has
    /// no declaration for binds the argument as passed.
    // Cost: O(1), as `itemize_plain_scalar_param`.
    #[inline]
    pub(super) fn itemize_fast_method_arg(pd: Option<&crate::ast::ParamDef>, val: Value) -> Value {
        match pd {
            Some(pd) => Self::itemize_plain_scalar_param(pd, val),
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
        cf: &crate::opcode::CompiledFunction,
        param_idx: usize,
        val: Value,
    ) -> Value {
        match cf.param_itemize_on_bind.get(param_idx) {
            Some(mode) => Self::apply_scalar_param_bind(*mode, val),
            None => Self::itemize_plain_scalar_param(&cf.param_defs[param_idx], val),
        }
    }

    #[inline]
    pub(super) fn apply_scalar_param_bind(mode: ScalarParamBind, val: Value) -> Value {
        // Binding a Raku parameter hllizes a raw collection or BOOT scalar box
        // argument (ADR-12666, #12881). A container (`is rw`, `\v` of a
        // variable) keeps what it holds.
        let val = if val.needs_hllize_for_binding() {
            val.hllize_for_binding()
        } else {
            val
        };
        match mode {
            // A read-only Scalar argument (another routine's parameter
            // returned bare, #17094) holds a value nothing can change: the
            // parameter gets that value in its own item, as rakudo binds a
            // fresh read-only container, rather than reading every use
            // through the caller's cell (#20099).
            ScalarParamBind::Itemize if val.is_container_ref() => match readonly_cell_value(&val) {
                Some(inner) => Self::itemize_scalar_store_value(inner),
                None => Self::itemize_scalar_store_value(val),
            },
            ScalarParamBind::Itemize => Self::itemize_scalar_store_value(val),
            ScalarParamBind::Keep => val,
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
            ScalarParamBind::Itemize | ScalarParamBind::Keep => crate::ast::ReadonlyKind::Alias,
        }
    }

    /// The readonly kind of parameter `param_idx` of a compiled routine, from
    /// its precomputed bind mode (see [`Self::readonly_kind_for_bind`]).
    // Cost: O(1) (the per-declaration derivation for a chunk without the
    // precompute).
    #[inline]
    pub(crate) fn compiled_param_readonly_kind(
        cf: &crate::opcode::CompiledFunction,
        param_idx: usize,
    ) -> crate::ast::ReadonlyKind {
        let mode = match cf.param_itemize_on_bind.get(param_idx) {
            Some(mode) => *mode,
            None => cf
                .param_defs
                .get(param_idx)
                .map_or(ScalarParamBind::Itemize, Self::scalar_param_bind),
        };
        Self::readonly_kind_for_bind(mode)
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
        let has_trait = |name: &str| pd.traits.iter().any(|t| t == name);
        if pd.sigilless
            || pd.is_invocant
            || pd.name.starts_with(['@', '%', '&'])
            || has_trait("raw")
            || has_trait("rw")
            // The name half of `itemize_scalar_store`'s own guard, folded in so
            // the precomputed mode answers the whole question.
            || Self::name_is_itemize_exempt(&pd.name)
        {
            return ScalarParamBind::Keep;
        }
        if !has_trait("copy")
            && pd
                .type_constraint
                .as_deref()
                .is_some_and(nominal_type_skips_item_wrap)
        {
            return ScalarParamBind::Decont;
        }
        ScalarParamBind::Itemize
    }
}

/// Does a `$` parameter whose nominal type is `tc` bind WITHOUT the read-only
/// Scalar wrapper?
///
/// Rakudo's binder wraps a plain `$` parameter only when its nominal type
/// relates to `Iterable` either way (`nqp::istype($nomtype, Iterable) ||
/// nqp::istype(Iterable, $nomtype)`). Otherwise the value "can't flatten" and
/// is bound as itself, so `.VAR` of an `Int $a` is the `Int` (#20128):
///
/// - `Mu`, `Any` and `Cool` (which `Iterable` is) and `Iterable` itself wrap;
/// - a builtin type wraps exactly when it composes `Iterable` (`List`, `Hash`,
///   `Seq`, `Range`, ...), per the raku-adjudicated type catalog;
/// - any other builtin type (`Int`, `Str`, `Pair`, `Set`, `Junction`, ...)
///   and a builtin role (`Numeric`, `Callable`, `Positional`, ...) does not.
///
/// A name the catalog does not know -- a user class or role, a subset --
/// still wraps: this declaration-only predicate (precomputed per routine) has
/// no type registry to tell whether it composes `Iterable`, and wrapping one
/// that does would change how it flattens, not only what `.VAR` answers.
// Cost: O(len(tc)) plus O(m) for a catalog type, m = its MRO length.
fn nominal_type_skips_item_wrap(tc: &str) -> bool {
    // `Positional:D`, `Positional[Int]`, `Positional(Any)` (a coercion whose
    // nominal target is `Positional`) all reduce to the base name.
    let base = tc.split(['(', '[', ':']).next().unwrap_or(tc);
    match base {
        "Mu" | "Any" | "Cool" | "Iterable" => false,
        _ if crate::builtin_types::catalog::builtin_type_info(base).is_some() => {
            !crate::builtin_types::catalog::builtin_type_has_role(base, "Iterable")
        }
        _ => crate::builtin_types::catalog::is_catalog_role(base),
    }
}
