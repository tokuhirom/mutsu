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
    /// A `$` parameter whose nominal type is a user class, role or subset:
    /// whether it relates to `Iterable` is the type registry's answer, so
    /// the binder resolves it to [`Self::Itemize`] or [`Self::Decont`]
    /// ([`Interpreter::resolve_param_bind`], #20151). Where nothing resolves
    /// it (the compiler's `@a = $x`), it is `Itemize`.
    Nominal,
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
    pub(crate) fn itemize_plain_scalar_param(
        &self,
        pd: &crate::ast::ParamDef,
        val: Value,
    ) -> Value {
        Self::apply_scalar_param_bind(
            self.resolve_param_bind(Self::scalar_param_bind(pd), pd),
            val,
        )
    }

    /// [`Self::itemize_plain_scalar_param`] for a positional argument the
    /// compiled method fast binder takes: a plain `$` parameter holds a List
    /// argument as one item (`method m($k) { %h{$k} }` stores one key, not a
    /// slice), as the sub binders' parameters do. A parameter the binder has
    /// no declaration for binds the argument as passed.
    // Cost: O(1), as `itemize_plain_scalar_param`.
    #[inline]
    pub(super) fn itemize_fast_method_arg(
        &self,
        pd: Option<&crate::ast::ParamDef>,
        val: Value,
    ) -> Value {
        match pd {
            Some(pd) => self.itemize_plain_scalar_param(pd, val),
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
            Some(&ScalarParamBind::Nominal) => Self::apply_scalar_param_bind(
                self.resolve_param_bind(ScalarParamBind::Nominal, &cf.param_defs[param_idx]),
                val,
            ),
            Some(mode) => Self::apply_scalar_param_bind(*mode, val),
            None => self.itemize_plain_scalar_param(&cf.param_defs[param_idx], val),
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
            ScalarParamBind::Itemize | ScalarParamBind::Nominal if val.is_container_ref() => {
                match readonly_cell_value(&val) {
                    Some(inner) => Self::itemize_scalar_store_value(inner),
                    None => Self::itemize_scalar_store_value(val),
                }
            }
            // An unresolved user nominal type keeps the wrap.
            ScalarParamBind::Itemize | ScalarParamBind::Nominal => {
                Self::itemize_scalar_store_value(val)
            }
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
            ScalarParamBind::Itemize | ScalarParamBind::Keep | ScalarParamBind::Nominal => {
                crate::ast::ReadonlyKind::Alias
            }
        }
    }

    /// The readonly kind of parameter `param_idx` of a compiled routine, from
    /// its precomputed bind mode (see [`Self::readonly_kind_for_bind`]).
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
            None => Self::scalar_param_bind(pd),
        };
        Self::readonly_kind_for_bind(self.resolve_param_bind(mode, pd))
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
        if has_trait("copy") {
            return ScalarParamBind::Itemize;
        }
        match pd
            .type_constraint
            .as_deref()
            .map(nominal_type_skips_item_wrap)
        {
            Some(Some(true)) => ScalarParamBind::Decont,
            Some(None) => ScalarParamBind::Nominal,
            Some(Some(false)) | None => ScalarParamBind::Itemize,
        }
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
        if mode != ScalarParamBind::Nominal {
            return mode;
        }
        match pd.type_constraint.as_deref() {
            Some(tc) if self.user_type_skips_item_wrap(nominal_base(tc)) => ScalarParamBind::Decont,
            _ => ScalarParamBind::Itemize,
        }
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
        let generation = self.registry_write_generation();
        {
            let mut memo = self.types.nominal_bind_memo.borrow_mut();
            if memo.generation != Some(generation) {
                memo.answers.clear();
                memo.generation = Some(generation);
            } else if let Some(hit) = memo.answers.get(&sym) {
                return *hit;
            }
        }
        let answer = self.user_type_skips_item_wrap_uncached(name);
        if self.registry_write_generation() == generation {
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
        let mut name = name.to_string();
        // A subset chain cannot be longer than the registry; the bound only
        // stops a cyclic `subset A of B; subset B of A` from looping.
        for _ in 0..64 {
            let base = self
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

/// The nominal type a constraint names: `Positional:D`, `Positional[Int]` and
/// `Positional(Any)` (a coercion whose nominal target is `Positional`) all
/// reduce to `Positional`; a qualified `Foo::Bar` stays whole.
// Cost: O(len(tc)).
pub(crate) fn nominal_base(tc: &str) -> &str {
    let base = tc.split(['(', '[']).next().unwrap_or(tc);
    base.strip_suffix(":D")
        .or_else(|| base.strip_suffix(":U"))
        .or_else(|| base.strip_suffix(":_"))
        .unwrap_or(base)
}

/// Does a `$` parameter whose nominal type is `tc` bind WITHOUT the read-only
/// Scalar wrapper? `None` for a type only the registry can answer for.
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
/// is `None`: whether it composes `Iterable` is in the type registry, which
/// this declaration-only predicate (precomputed per routine) does not have.
/// The binder resolves it ([`Interpreter::resolve_param_bind`], #20151).
// Cost: O(len(tc)) plus O(m) for a catalog type, m = its MRO length.
pub(crate) fn nominal_type_skips_item_wrap(tc: &str) -> Option<bool> {
    let base = nominal_base(tc);
    // A sized buffer alias (`buf8`, `blob16`, ...) names its parameterized
    // type (`Buf[uint8]`), which is the catalog's key (#20199).
    let canonical;
    let base = if crate::builtin_types::catalog::builtin_type_info(base).is_none() {
        canonical = crate::runtime::utils::normalize_buf_type_name(base);
        canonical.as_str()
    } else {
        base
    };
    match base {
        "Mu" | "Any" | "Cool" | "Iterable" => Some(false),
        _ if crate::builtin_types::catalog::builtin_type_info(base).is_some() => Some(
            !crate::builtin_types::catalog::builtin_type_has_role(base, "Iterable"),
        ),
        _ if crate::builtin_types::catalog::is_catalog_role(base) => Some(true),
        _ => None,
    }
}
