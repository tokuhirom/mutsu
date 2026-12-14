//! The interned names a [`MethodDef`](super::MethodDef) dispatch needs.
//!
//! A method's parameter names and its source file never change once the
//! method is declared, yet the compiled-method fast path used to hand each of
//! them to [`Symbol::intern`] on every call — a thread-local string-hash probe
//! per name per call (#10961). [`MethodDefSyms`] interns them once, on the
//! first dispatch, and every later call (the def lives behind an `Arc` in the
//! method resolve caches) reads the stored `Symbol`s.
//!
//! The cache is filled lazily rather than at each of the many `MethodDef`
//! construction sites, so a site cannot forget it. That relies on the cached
//! fields never being reassigned after construction — nothing does today; a
//! new mutation of `params`, `param_defs[..].name` or `source_file` on an
//! existing def must build a fresh `MethodDefSyms::default()` alongside it.

use crate::symbol::Symbol;
use std::sync::OnceLock;

#[derive(Debug, Clone, Default)]
pub(crate) struct MethodDefSyms {
    params: OnceLock<Box<[Symbol]>>,
    param_storage: OnceLock<Box<[String]>>,
    param_def_names: OnceLock<Box<[Symbol]>>,
    /// Memo of [`super::MethodDef::param_binds`].
    param_binds: OnceLock<Box<[crate::vm::ScalarParamBind]>>,
    source_file: OnceLock<Option<Symbol>>,
    named_fast: OnceLock<Box<[Option<NamedFast>]>>,
    /// Each parameter's attribute base name, interned, for an attributive
    /// parameter (`:$!x` -> `x`); `None` for any other.
    attr_bases: OnceLock<Box<[Option<Symbol>]>>,
    /// Memo of [`super::MethodDef::default_prologue`].
    default_prologue: OnceLock<Box<[bool]>>,
    /// Memo of [`super::MethodDef::rw_scalar_positionals`].
    rw_scalar_positionals: OnceLock<std::sync::Arc<[(usize, String)]>>,
    /// Memo of [`super::MethodDef::has_container_params`].
    container_params: OnceLock<bool>,
    /// `role_param_bindings`' names interned, with the very bindings list
    /// they were interned from: the composer replaces that list on cloned
    /// defs (whose `syms` came along), so a reader checks it still holds the
    /// same `Arc` before trusting the symbols.
    role_binding_syms: OnceLock<RoleBindingSyms>,
    /// Memo of `MethodDef::signature_name_tokens` (`vm_role_binding_observers`).
    pub(crate) signature_name_tokens: OnceLock<Option<Box<rustc_hash::FxHashSet<Symbol>>>>,
    /// The frame plan of a compiled call (`vm_method_frame_plan`), checked
    /// against the owner and compiled code it was built for on every use.
    pub(crate) frame_plan: OnceLock<crate::vm::vm_method_frame_plan::MethodFramePlan>,
    /// Memo of the fast binder's per-parameter env decision that depends on
    /// the method and its compiled code only
    /// (`Interpreter::fast_param_env_mask`), with the address of the
    /// `CompiledCode` it was computed for.
    pub(crate) fast_param_env: OnceLock<(usize, Box<[bool]>)>,
}

type RoleBindingSyms = (
    std::sync::Arc<Vec<(String, crate::value::Value)>>,
    Box<[Symbol]>,
);

/// What the compiled-method fast path needs to bind a plain named scalar
/// parameter (`Num :$value = 1e0`) without the general binder: its type check,
/// and the value an unsupplied call binds.
#[derive(Debug, Clone)]
pub(crate) struct NamedFast {
    pub(crate) check: crate::opcode::FastParamCheck,
    /// The constant default, already verified against `check`; `None` keeps
    /// an unsupplied call on the general binder.
    pub(crate) fill: Option<crate::value::Value>,
}

impl super::MethodDef {
    /// The interned names of `role_param_bindings`, index for index, or
    /// `None` when the def has no bindings or its list is not the one first
    /// interned (see [`MethodDefSyms`]'s `role_binding_syms`).
    // Cost: O(1) after the first call; O(b) once, b = the bindings.
    pub(crate) fn role_binding_syms(&self) -> Option<&[Symbol]> {
        let bindings = self.role_param_bindings.as_ref()?;
        let (held, syms) = self.syms.role_binding_syms.get_or_init(|| {
            (
                std::sync::Arc::clone(bindings),
                bindings.iter().map(|(n, _)| Symbol::intern(n)).collect(),
            )
        });
        std::sync::Arc::ptr_eq(held, bindings).then_some(&**syms)
    }

    /// The storage key of `params[i]`: its name, or the term key of a
    /// sigilless parameter (ADR-12441), whose `param_defs[i]` says so.
    // Cost: O(1) after the first call; O(p) once, p = number of parameters.
    #[inline]
    pub(crate) fn param_storage_names(&self) -> &[String] {
        self.syms.param_storage.get_or_init(|| {
            self.params
                .iter()
                .enumerate()
                .map(|(i, n)| match self.param_defs.get(i) {
                    Some(pd) if pd.name == *n => pd.storage_name().into_owned(),
                    _ => n.clone(),
                })
                .collect()
        })
    }

    /// [`Self::param_storage_names`], interned.
    // Cost: O(1) after the first call; O(p) once, p = number of parameters.
    #[inline]
    pub(crate) fn param_syms(&self) -> &[Symbol] {
        self.syms.params.get_or_init(|| {
            self.param_storage_names()
                .iter()
                .map(|n| Symbol::intern(n))
                .collect()
        })
    }

    /// `param_defs[i].storage_name()`, interned.
    // Cost: O(1) after the first call; O(p) once, p = number of parameters.
    #[inline]
    pub(crate) fn param_def_name_syms(&self) -> &[Symbol] {
        self.syms.param_def_names.get_or_init(|| {
            self.param_defs
                .iter()
                .map(|pd| Symbol::intern(&pd.storage_name()))
                .collect()
        })
    }

    /// The bind mode of each of `param_defs`
    /// (`Interpreter::scalar_param_bind`); a user nominal type stays
    /// unresolved, for the binder to resolve against the registry.
    // Cost: O(1) after the first call; O(p) once, p = number of parameters.
    #[inline]
    pub(crate) fn param_binds(&self) -> &[crate::vm::ScalarParamBind] {
        self.syms.param_binds.get_or_init(|| {
            self.param_defs
                .iter()
                .map(crate::runtime::Interpreter::scalar_param_bind)
                .collect()
        })
    }

    /// The fast-path plan for `param_defs[i]` when it is a plain named scalar
    /// parameter whose type check and default the fast binder can answer
    /// itself; `None` for every other parameter.
    // Cost: O(1) after the first call; O(p) once, p = number of parameters.
    #[inline]
    pub(crate) fn named_fast(&self, i: usize) -> Option<&NamedFast> {
        self.syms
            .named_fast
            .get_or_init(|| self.param_defs.iter().map(NamedFast::of_param).collect())
            .get(i)
            .and_then(Option::as_ref)
    }

    /// The interned attribute base name of `param_defs[i]` when it is an
    /// attributive parameter (`:$!x`, `:@.y`).
    // Cost: O(1) after the first call; O(p) interns once, p = parameters.
    #[inline]
    pub(crate) fn param_attr_base(&self, i: usize) -> Option<Symbol> {
        self.syms
            .attr_bases
            .get_or_init(|| {
                self.param_defs
                    .iter()
                    .map(|pd| crate::value::attr_twigil_base(&pd.name).map(|(b, _)| Symbol::intern(b)))
                    .collect()
            })
            .get(i)
            .copied()
            .flatten()
    }

    /// Whether the method fast binder may defer an omitted `param_defs[i]`'s
    /// default to its default prologue (`vm_method_default_prologue`).
    // Cost: O(1) after the first call; O(p * (d + p)) once, p = parameters,
    // d = size of a default expression.
    #[inline]
    pub(crate) fn default_prologue(&self, i: usize) -> bool {
        self.syms
            .default_prologue
            .get_or_init(|| {
                crate::vm::vm_method_default_prologue::default_prologue_safety(&self.param_defs)
            })
            .get(i)
            .copied()
            .unwrap_or(false)
    }

    /// `rw_scalar_positional_params` of this def's signature, shared: a
    /// deferral frame records it on every call of a method in a program that
    /// names a deferral builtin, and almost never reads it.
    // Cost: O(1) after the first call; O(p) once, p = parameters.
    #[inline]
    pub(crate) fn rw_scalar_positionals(&self) -> std::sync::Arc<[(usize, String)]> {
        std::sync::Arc::clone(self.syms.rw_scalar_positionals.get_or_init(|| {
            super::builtins_dispatch_next::rw_scalar_positional_params(&self.param_defs).into()
        }))
    }

    /// Whether a non-invocant parameter binds the caller's container
    /// (`is raw`, `is rw`, sigilless): the method fast binder then promotes
    /// its admitted arguments first (`vm_method_container_params`).
    // Cost: O(1) after the first call; O(p) once, p = number of parameters.
    #[inline]
    pub(crate) fn has_container_params(&self) -> bool {
        *self.syms.container_params.get_or_init(|| {
            self.param_defs
                .iter()
                .any(|pd| !pd.is_invocant && pd.binds_caller_container())
        })
    }

    /// `source_file`, interned.
    // Cost: O(1) after the first call.
    #[inline]
    pub(crate) fn source_file_sym(&self) -> Option<Symbol> {
        *self
            .syms
            .source_file
            .get_or_init(|| self.source_file.as_deref().map(Symbol::intern))
    }
}

/// [`NamedFast::of_param`] reduced to what the light named-call plan stores:
/// `None` when the fast path cannot serve `pd`, else its constant default.
// Cost: O(1).
pub(crate) fn named_fast_fill(pd: &crate::ast::ParamDef) -> Option<Option<crate::value::Value>> {
    let plan = NamedFast::of_param(pd)?;
    // The light named-call plan binds without a definiteness check, so a
    // `:D`/`:U` named parameter keeps the general binder there.
    if matches!(
        plan.check,
        crate::opcode::FastParamCheck::Fast {
            smiley: Some(_),
            ..
        }
    ) {
        return None;
    }
    // `UInt` is a subset of `Int`: an omitted `UInt :$n` binds its refinee
    // `Int`, which only the general binder knows (the light bind would seed
    // the `UInt` type object).
    if matches!(
        plan.check,
        crate::opcode::FastParamCheck::Fast {
            kind: crate::opcode::FastParamType::UInt,
            ..
        }
    ) {
        return None;
    }
    Some(plan.fill)
}

impl NamedFast {
    /// Whether an unsupplied `pd` (whose plan this is) binds the type object
    /// `missing_optional_param_value` gives it, so the fast
    /// binder can bind the omission without the general binder.
    ///
    /// That is a parameter with no default at all (a non-constant default
    /// leaves `fill` empty and needs the general binder to evaluate it) whose
    /// type is untyped or a plain built-in: the general binder's own omitted
    /// value (`omitted_optional_param_value`) only differs from that type
    /// object for a subset (`UInt` binds its refinee `Int`) or a user type, and
    /// a `:D` smiley makes the omission an error the general binder raises.
    // Cost: O(1).
    pub(crate) fn binds_type_object_when_omitted(&self, pd: &crate::ast::ParamDef) -> bool {
        use crate::opcode::{FastParamCheck, FastParamType};
        pd.default.is_none()
            && match self.check {
                FastParamCheck::Unconstrained | FastParamCheck::RequiresAny => true,
                FastParamCheck::ImplicitCallable => false,
                FastParamCheck::Fast { kind, smiley, .. } => {
                    smiley.is_none() && !matches!(kind, FastParamType::UInt)
                }
            }
    }

    // Cost: O(1).
    pub(crate) fn of_param(pd: &crate::ast::ParamDef) -> Option<Self> {
        use crate::opcode::{CompiledFunction, FastParamCheck};
        if !pd.named
            || pd.has_traits()
            || pd.slurpy
            || pd.double_slurpy
            || pd.onearg
            || pd.sigilless
            || pd.is_invocant
            || pd.required
            || pd.where_constraint.is_some()
            || pd.sub_signature.is_some()
            || pd.outer_sub_signature.is_some()
            || pd.code_signature.is_some()
            || pd.literal_value.is_some()
            || pd.shape_constraints.is_some()
            || pd.captured_type_name().is_some()
            || pd.name == "_"
            || pd.name == "self"
            || crate::value::attr_twigil_base(&pd.name).is_some()
            || !pd
                .name
                .as_bytes()
                .first()
                .is_some_and(|b| b.is_ascii_alphabetic() || *b == b'_')
        {
            return None;
        }
        // A native (`int`, `num`, ...) constraint binds a wrapped value, which
        // only the general binder produces.
        if pd
            .type_constraint
            .as_deref()
            .is_some_and(|tc| !tc.as_bytes().first().is_some_and(u8::is_ascii_uppercase))
        {
            return None;
        }
        let check = FastParamCheck::of_param(pd)?;
        if matches!(check, FastParamCheck::ImplicitCallable) {
            return None;
        }
        // A `:D`/`:U` smiley is part of the check: a value that fails it is
        // refused by `accepts`, so the call keeps the general binder, which
        // raises the concreteness error.
        let fill = pd
            .default
            .as_ref()
            .and_then(CompiledFunction::constant_default_value)
            .filter(|value| Self::check_admits(check, value));
        Some(Self { check, fill })
    }

    /// Whether `value` passes `check`, its definiteness smiley included.
    // Cost: O(1).
    fn check_admits(check: crate::opcode::FastParamCheck, value: &crate::value::Value) -> bool {
        use crate::opcode::FastParamCheck;
        match check {
            // A `Mu`-only argument to an untyped parameter is refused by the
            // caller's `named_mu_only_arg` gate.
            FastParamCheck::Unconstrained | FastParamCheck::RequiresAny => true,
            FastParamCheck::ImplicitCallable => false,
            FastParamCheck::Fast {
                kind,
                name_sym,
                smiley,
            } => {
                crate::runtime::Interpreter::fast_type_check_tagged(value, kind, name_sym)
                    && smiley.is_none_or(|smiley| {
                        crate::runtime::Interpreter::light_param_smiley_admits(value, smiley)
                    })
            }
        }
    }

    /// Whether the supplied `value` satisfies the parameter's type, as far as
    /// the fast path can tell without an interpreter.
    // Cost: O(1).
    pub(crate) fn accepts(&self, value: &crate::value::Value) -> bool {
        Self::check_admits(self.check, value)
    }

    /// The value a supplied argument is checked and bound as. A typed `$`
    /// parameter is read-only, so a variable passed as `:$flag` (or
    /// `:flag($v)`) contributes the value its container holds, as the light
    /// sub binder reads a named argument (`vm_call_light_typed`). Checking
    /// the container itself refused every such call, which then paid the
    /// general binder (~17k instructions; ML::TriesWithFrequencies passes
    /// `:$merge-clones` on every recursive `merge`, #15235). An untyped
    /// parameter's argument is left as it is, and so is anything that is
    /// not a variable reference or a container: the check refuses a Proxy
    /// or an element reference, which the general binder fetches.
    // Cost: O(1).
    pub(crate) fn supplied_value(
        &self,
        pd: &crate::ast::ParamDef,
        value: crate::value::Value,
    ) -> crate::value::Value {
        if matches!(self.check, crate::opcode::FastParamCheck::Fast { .. })
            && !pd.name.starts_with(['@', '%', '&'])
        {
            crate::runtime::types::unwrap_varref_value(value).into_deref()
        } else {
            value
        }
    }
}
