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

pub(crate) use crate::opcode::named_fast::{AttributiveFill, NamedFast, named_fast_fill};
use crate::symbol::Symbol;
use std::sync::OnceLock;

#[derive(Debug, Clone, Default)]
pub(crate) struct MethodDefSyms {
    params: OnceLock<Box<[Symbol]>>,
    param_storage: OnceLock<Box<[String]>>,
    param_def_names: OnceLock<Box<[Symbol]>>,
    /// Memo of [`super::MethodDef::param_binds`].
    param_binds: OnceLock<Box<[crate::vm::ScalarParamBind]>>,
    /// Memo of [`super::MethodDef::return_type_sym`].
    return_type: OnceLock<Option<Symbol>>,
    /// Memo of [`super::MethodDef::param_nominal_syms`].
    param_nominals: OnceLock<Box<[Option<Symbol>]>>,
    source_file: OnceLock<Option<Symbol>>,
    named_fast: OnceLock<Box<[Option<NamedFast>]>>,
    /// Memo of [`super::MethodDef::plain_named_fast`].
    plain_named: OnceLock<Box<[bool]>>,
    /// Memo of [`super::MethodDef::user_typed`].
    user_typed: OnceLock<Box<[bool]>>,
    /// Memo of [`super::MethodDef::attributive_fill`].
    attributive_fills: OnceLock<Box<[Option<AttributiveFill>]>>,
    /// Each parameter's attribute base name, interned, for an attributive
    /// parameter (`:$!x` -> `x`); `None` for any other.
    attr_bases: OnceLock<Box<[Option<Symbol>]>>,
    /// Memo of [`super::MethodDef::default_prologue`].
    default_prologue: OnceLock<Box<[bool]>>,
    /// Memo of [`super::MethodDef::where_prologue`].
    where_prologue: OnceLock<Box<[u32]>>,
    /// Memo of [`super::MethodDef::rw_scalar_positionals`].
    rw_scalar_positionals: OnceLock<std::sync::Arc<[(usize, String)]>>,
    /// Memo of [`super::MethodDef::has_container_params`].
    container_params: OnceLock<bool>,
    /// Memo of [`super::MethodDef::has_light_array_slurpy`].
    light_array_slurpy: OnceLock<bool>,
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
    /// Memo of [`super::MethodDef::param_readonly_marks`].
    param_readonly_marks: OnceLock<Box<[ParamReadonlyMark]>>,
    called_by_core: bool,
}

impl MethodDefSyms {
    /// The empty memos of a method declared as `name`.
    // Cost: O(1).
    pub(crate) fn of_method(name: &str) -> Self {
        Self {
            called_by_core: matches!(
                name,
                "AT-POS"
                    | "AT-KEY"
                    | "EXISTS-POS"
                    | "EXISTS-KEY"
                    | "DELETE-POS"
                    | "DELETE-KEY"
                    | "ASSIGN-POS"
                    | "ASSIGN-KEY"
                    | "BIND-POS"
                    | "BIND-KEY"
                    | "FALLBACK"
            ),
            ..Self::default()
        }
    }

    /// Whether the method is one a subscript or a failed lookup calls. Such a
    /// call does not tell which of its arguments are native values, so a
    /// native parameter takes a boxed one.
    // Cost: O(1).
    pub(crate) fn is_called_by_core(&self) -> bool {
        self.called_by_core
    }
}

/// What the fast binder's readonly marking does with one parameter
/// (`Interpreter::mark_fast_method_params_readonly`): a function of its
/// declaration alone.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum ParamReadonlyMark {
    /// Not a `$` scalar the marking covers: unnamed, a type or capture
    /// only, sigilless, the invocant, attributive, `@` or `%`.
    Skip,
    /// `is rw` / `is copy` / `is raw`: writable, so a caller's mark of the
    /// same name is dropped for the frame.
    Writable,
    /// Read-only, marked with its bind's kind.
    Mark,
    /// A rename (`:p(:$x)`): the body's variable is the leaf `$x`, and the
    /// traits written on the parameter are the leaf's (#23370).
    Leaf { sym: Symbol, writable: bool },
}

/// The variable a rename parameter (`:p(:$x)`, `:p(:q($x))`) binds; `None`
/// when `pd` is no rename or its leaf is no `$` scalar.
// Cost: O(d), d = levels of the rename.
fn rename_scalar_leaf(pd: &crate::ast::ParamDef) -> Option<Symbol> {
    if !pd.named_alias {
        return None;
    }
    let mut leaf = pd;
    while let Some(sub) = leaf.sub_signature.as_deref() {
        let [inner] = sub else { return None };
        leaf = inner;
    }
    let scalar = !std::ptr::eq(leaf, pd)
        && !leaf.name.is_empty()
        && !leaf.sigilless
        && !leaf.name.starts_with(['@', '%', '&', '!', '.']);
    scalar.then(|| Symbol::intern(&leaf.storage_name()))
}

type RoleBindingSyms = (
    std::sync::Arc<Vec<(String, crate::value::Value)>>,
    Box<[Symbol]>,
);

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
    /// Each parameter's [`ParamReadonlyMark`], decided once from its
    /// declaration (its name's sigil and twigil, its traits).
    // Cost: O(1) after the first call; O(p * t) once, p = number of
    // parameters, t = traits per parameter.
    pub(crate) fn param_readonly_marks(&self) -> &[ParamReadonlyMark] {
        self.syms.param_readonly_marks.get_or_init(|| {
            self.param_defs
                .iter()
                .map(|pd| {
                    let writable = pd
                        .traits
                        .iter()
                        .any(|t| t == "rw" || t == "copy" || t == "raw");
                    if let Some(sym) = rename_scalar_leaf(pd) {
                        ParamReadonlyMark::Leaf { sym, writable }
                    } else if pd.name.is_empty()
                        || pd.is_type_only()
                        || pd.is_parens()
                        || pd.sigilless
                        || pd.is_invocant
                        || pd.name.starts_with(['!', '.', '@', '%'])
                    {
                        ParamReadonlyMark::Skip
                    } else if writable {
                        ParamReadonlyMark::Writable
                    } else {
                        ParamReadonlyMark::Mark
                    }
                })
                .collect()
        })
    }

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
                .map(crate::vm::vm_scalar_param_bind::scalar_param_bind)
                .collect()
        })
    }

    /// The method's `--> T` return spec, interned once (#22593).
    // Cost: O(1) after the first call.
    pub(crate) fn return_type_sym(&self) -> Option<Symbol> {
        *self
            .syms
            .return_type
            .get_or_init(|| self.return_type.as_deref().map(Symbol::intern))
    }

    /// For each parameter whose [`Self::param_binds`] mode is
    /// `ScalarParamBind::Nominal`, its nominal type name interned; `None` for
    /// every other parameter. Lets the binder ask the registry by symbol
    /// instead of looking the type's text up on every call (#22593).
    // Cost: O(1) after the first call; O(p) interns once, p = parameters.
    pub(crate) fn param_nominal_syms(&self) -> &[Option<Symbol>] {
        self.syms.param_nominals.get_or_init(|| {
            self.param_defs
                .iter()
                .zip(self.param_binds())
                .map(|(pd, bind)| {
                    (*bind == crate::vm::ScalarParamBind::Nominal)
                        .then_some(pd.type_constraint.as_deref())
                        .flatten()
                        .map(|tc| Symbol::intern(crate::vm::vm_scalar_param_bind::nominal_base(tc)))
                })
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
            .get_or_init(|| {
                self.param_defs
                    .iter()
                    .map(|pd| match crate::vm::named_alias_inner(pd) {
                        // An alias's plan is its outer parameter's, as if it
                        // had no inner one (`named_arg_value` reads both names).
                        Some(_) => NamedFast::of_method_param(&crate::ast::ParamDef {
                            sub_signature: None,
                            named_alias: false,
                            ..pd.clone()
                        }),
                        None => NamedFast::of_method_param(pd),
                    })
                    .collect()
            })
            .get(i)
            .and_then(Option::as_ref)
    }

    /// [`named_fast`](Self::named_fast) for a parameter one argument key
    /// alone binds, its own name: a plain `:$x`, not a named alias. The plan
    /// then decides an argument by comparing that name.
    // Cost: O(1) after the first call; O(p) once, p = number of parameters.
    #[inline]
    pub(crate) fn plain_named_fast(&self, i: usize) -> Option<&NamedFast> {
        let plan = self.named_fast(i)?;
        let plain = self.syms.plain_named.get_or_init(|| {
            self.param_defs
                .iter()
                .map(|pd| {
                    pd.sub_signature.is_none()
                        && crate::vm::vm_named_param_keys::named_param_key(pd) == Some(&*pd.name)
                })
                .collect()
        });
        plain.get(i).copied().unwrap_or(false).then_some(plan)
    }

    /// Whether `param_defs[i]` is a plain scalar typed with a user type (`K $x`,
    /// `K :$x`), which the method's type cache answers for
    /// (`Interpreter::method_user_named_ok`, `method_user_arg_ok`); a named one
    /// only when [`named_fast`](Self::named_fast) has no plan for it.
    // Cost: O(1) after the first call; O(p) once, p = number of parameters.
    #[inline]
    pub(crate) fn user_typed(&self, i: usize) -> bool {
        self.syms
            .user_typed
            .get_or_init(|| {
                self.param_defs
                    .iter()
                    .enumerate()
                    .map(|(i, pd)| {
                        use crate::opcode::FastParamCheck;
                        FastParamCheck::nominal_of_param(pd).is_some()
                            || (FastParamCheck::nominal_of_named_param(pd).is_some()
                                && self.named_fast(i).is_none())
                    })
                    .collect()
            })
            .get(i)
            .copied()
            .unwrap_or(false)
    }

    /// What the attributive `param_defs[i]` stores when omitted, when its
    /// default is a constant.
    // Cost: O(1) after the first call; O(p) once, p = number of parameters.
    #[inline]
    pub(crate) fn attributive_fill(&self, i: usize) -> Option<&AttributiveFill> {
        self.syms
            .attributive_fills
            .get_or_init(|| self.param_defs.iter().map(AttributiveFill::of_param).collect())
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

    /// The positional parameters whose `where` clause the method fast binder
    /// runs in the finished frame, ahead of the body, in binding order
    /// (`run_method_where_prologue`): the clauses the light sub call runs
    /// there (`positional_where_deferrable`), of a parameter that is always
    /// given an argument. A clause with a `once` keeps the general binder,
    /// which gives a wrapped method's call a `once` of its own. Empty for a
    /// multi, whose dispatch runs them.
    // Cost: O(1) after the first call; O(p * (w + p)) once, p = parameters,
    // w = size of a clause.
    #[inline]
    pub(crate) fn where_prologue(&self) -> &[u32] {
        self.syms.where_prologue.get_or_init(|| {
            if self.is_multi {
                return Box::default();
            }
            use crate::opcode::positional_prologue::positional_where_deferrable;
            use crate::param_code::ParamCode;
            self.param_defs
                .iter()
                .enumerate()
                .filter(|(i, pd)| {
                    pd.where_constraint.is_some()
                        && pd.default.is_none()
                        && !pd.optional_marker
                        && positional_where_deferrable(&self.param_defs, *i)
                        && !pd
                            .code
                            .chunks()
                            .and_then(|chunks| chunks.where_chunk.as_ref())
                            .is_some_and(|chunk| chunk.code.has_once)
                })
                .map(|(i, _)| i as u32)
                .collect()
        })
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

    /// Whether the signature declares a plain `*@x` the method fast binder
    /// fills (`vm_method_array_slurpy`). Not in a body that reads `@_`,
    /// which only the general binder keeps in step with the slurpy.
    // Cost: O(1) after the first call; O(p + n) once, p = parameters,
    // n = body size when there is such a parameter.
    #[inline]
    pub(crate) fn has_light_array_slurpy(&self) -> bool {
        *self.syms.light_array_slurpy.get_or_init(|| {
            self.param_defs
                .iter()
                .any(crate::vm::vm_method_array_slurpy::method_array_slurpy_light)
                && !crate::ast::body_reads_args_array(&self.body)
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
