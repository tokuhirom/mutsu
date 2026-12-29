//! The plan the compiled-method fast path binds a plain named scalar
//! parameter with. The compiler builds it for the light named-call plan and
//! the VM reads it, so it lives with the bytecode (ADR-22524 D3).

/// What the compiled-method fast path needs to bind a plain named scalar
/// parameter (`Num :$value = 1e0`) without the general binder: its type check,
/// and the value an unsupplied call binds.
#[derive(Debug, Clone)]
pub struct NamedFast {
    pub check: crate::opcode::FastParamCheck,
    /// The constant default, already verified against `check`; `None` keeps
    /// an unsupplied call on the general binder.
    pub fill: Option<crate::value::Value>,
}

/// The plan of `NamedFast::of_param_in` reduced to what the light named-call plan stores:
/// `None` when the fast path cannot serve `pd`, else its constant default.
// Cost: O(1).
pub fn named_fast_fill(pd: &crate::ast::ParamDef) -> Option<Option<crate::value::Value>> {
    // A required parameter (`UInt:D :degree(:$d)!`) is never bound when
    // omitted: the light named-call plan raises the missing-argument error
    // itself, and checks a supplied value against the whole spelling, smiley
    // and subset included (`light_type_check_by_name`). Its type therefore
    // only has to be one that check serves; a plain rename's outer type is
    // the one checked.
    if pd.required {
        if pd.default.is_some() {
            return None;
        }
        NamedFast::of_param_in(pd, true, true, true, true)?;
        return Some(None);
    }
    // `is copy` is the light plan's to bind (its own container), so it does
    // not keep a parameter off it here.
    let plan = NamedFast::of_param_in(pd, false, true, true, true)?;
    // A coercion binds only a value that needs none. An omitted one is served
    // by its default: a constant, an earlier parameter's value, or what the
    // prologue evaluates and coerces.
    if pd.type_constraint.as_deref().is_some_and(|tc| {
        crate::opcode::inline_param_admission::identity_coercion_base(tc).is_some()
    }) {
        return pd.default.is_some().then_some(plan.fill);
    }
    // The light named-call plan checks a supplied value against the whole
    // spelling, smiley included (`light_type_check_by_name`), but binds an
    // omitted one without a check: a `:D` parameter is served only with a
    // constant default (`fill`, already verified against the smiley), and a
    // `:U` one keeps the general binder.
    if let crate::opcode::FastParamCheck::Fast {
        smiley: Some(smiley),
        ..
    } = plan.check
        && (smiley != crate::opcode::TypeSmiley::Definite || plan.fill.is_none())
    {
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

/// What an omitted attributive named parameter with a constant default
/// (`:$!a = 3`, `:@!b = Empty`) stores in its attribute.
#[derive(Debug, Clone)]
pub enum AttributiveFill {
    /// A `$` parameter's immutable scalar.
    Scalar(crate::value::Value),
    /// An `@`/`%` parameter's empty container: the attribute's assignment
    /// from nothing, which is what the same parameter without a default does.
    EmptyContainer,
}

impl AttributiveFill {
    /// The fill of `pd`; `None` when it is not attributive, has no default, or
    /// has one that must be evaluated on each call.
    // Cost: O(1).
    pub fn of_param(pd: &crate::ast::ParamDef) -> Option<Self> {
        use crate::ast::Expr;
        use crate::opcode::CompiledFunction;
        use crate::value::ExprConstantExt as _;
        use crate::value::ValueView;
        let default = pd.default.as_ref()?;
        crate::value::attr_twigil_base(&pd.name)?;
        match crate::value::attr_twigil_sigil(&pd.name).unwrap_or('$') {
            // `Nil` is not a value to store: it resets the attribute, which
            // the general binder does.
            '$' => CompiledFunction::constant_default_value(default)
                .filter(|value| {
                    !value.is_nil()
                        && (matches!(default, Expr::Whatever | Expr::WhateverArg)
                            || CompiledFunction::is_immutable_scalar_literal(value))
                })
                .map(Self::Scalar),
            // Any other default for a hash is a type error the general binder
            // raises: neither `Empty` nor `[]` is Associative.
            '%' => matches!(default, Expr::Hash(pairs, _) if pairs.is_empty())
                .then_some(Self::EmptyContainer),
            '@' => {
                let inner = match default {
                    Expr::Grouped(inner) => inner.as_ref(),
                    other => other,
                };
                let empty = match inner {
                    Expr::Literal(_) => inner.constant_value().is_some_and(
                        |value| matches!(value.view(), ValueView::Slip(items) if items.is_empty()),
                    ),
                    Expr::ArrayLiteral(items) | Expr::BracketArray(items, _) => items.is_empty(),
                    _ => false,
                };
                empty.then_some(Self::EmptyContainer)
            }
            _ => None,
        }
    }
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
    pub fn binds_type_object_when_omitted(&self, pd: &crate::ast::ParamDef) -> bool {
        use crate::opcode::{FastParamCheck, FastParamType};
        // A required one (`:$x!`) is an error when omitted.
        !pd.required
            && pd.default.is_none()
            && match self.check {
                FastParamCheck::Unconstrained | FastParamCheck::RequiresAny => true,
                // `of_param_in` never plans one; refuse in the safe direction.
                FastParamCheck::ImplicitCallable | FastParamCheck::Nominal { .. } => false,
                FastParamCheck::Fast { kind, smiley, .. } => {
                    smiley.is_none()
                        && !matches!(
                            kind,
                            FastParamType::UInt
                                | FastParamType::AnyDefinite
                                | FastParamType::AnyUndefined
                        )
                }
            }
    }

    /// The plan for a method's parameter. An `is copy` one has a plan too: the
    /// method binders give it its own container (`bind_named_param_fast`), and
    /// a constant default is a value no store can reach through it.
    // Cost: O(t), t = traits.
    pub fn of_method_param(pd: &crate::ast::ParamDef) -> Option<Self> {
        Self::of_param_in(pd, false, true, false, false)
    }

    /// The plan for a plain named scalar, also admitting a named alias's outer
    /// parameter (`:degree(:$d)`) when `rename_ok`: its sub-signature is a
    /// rename the light named-call plan binds itself; and an `is copy`
    /// parameter when `copy_ok`, and a coercion to a core scalar type when
    /// `coerce_ok` (the caller then admits only values of the target type), and
    /// one with a `where` clause when `where_ok` (the caller then runs it).
    // Cost: O(t), t = traits.
    fn of_param_in(
        pd: &crate::ast::ParamDef,
        rename_ok: bool,
        copy_ok: bool,
        coerce_ok: bool,
        where_ok: bool,
    ) -> Option<Self> {
        use crate::opcode::{CompiledFunction, FastParamCheck};
        if !pd.named
            || (pd.has_traits()
                && !(copy_ok
                    && !pd.does_target
                    && pd.trait_args.is_empty()
                    && pd.traits.iter().all(|t| t == "copy")))
            || pd.slurpy
            || pd.double_slurpy
            || pd.onearg
            || pd.sigilless
            || pd.is_invocant
            || (pd.required && pd.default.is_some())
            || (pd.where_constraint.is_some() && !where_ok)
            || (pd.sub_signature.is_some() && !(rename_ok && pd.named_alias))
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
        let coercion = pd
            .type_constraint
            .as_deref()
            .filter(|_| coerce_ok)
            .and_then(FastParamCheck::of_identity_coercion);
        let check = match coercion {
            Some(check) => check,
            None => FastParamCheck::of_param(pd)?,
        };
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
            // `of_param_in` never plans a `Nominal`; refuse in the safe direction.
            FastParamCheck::ImplicitCallable | FastParamCheck::Nominal { .. } => false,
            FastParamCheck::Fast {
                kind,
                name_sym,
                smiley,
            } => {
                crate::opcode::fast_param_check::fast_type_check_tagged(value, kind, name_sym)
                    && smiley.is_none_or(|smiley| {
                        crate::opcode::fast_param_check::light_param_smiley_admits(value, smiley)
                    })
            }
        }
    }

    /// Whether the supplied `value` satisfies the parameter's type, as far as
    /// the fast path can tell without an interpreter.
    // Cost: O(1).
    pub fn accepts(&self, value: &crate::value::Value) -> bool {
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
    pub fn supplied_value(
        &self,
        pd: &crate::ast::ParamDef,
        value: crate::value::Value,
    ) -> crate::value::Value {
        if matches!(self.check, crate::opcode::FastParamCheck::Fast { .. })
            && !pd.name.starts_with(['@', '%', '&'])
        {
            match value.as_varref() {
                Some((_, inner, _)) => inner.clone(),
                None => value,
            }
            .into_deref()
        } else {
            value
        }
    }
}
