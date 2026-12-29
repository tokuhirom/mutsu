//! The parameter and type shapes the lean method frame
//! (`vm_method_lean_frame`) binds, asked once when a method-call plan is
//! installed (`lean_frame_eligible_with`) and by the phase-step and return
//! checks that share them.

use super::*;

/// A builtin value type a lean positional parameter may be constrained to,
/// checked per call with `type_matches_value` exactly as the general binder
/// checks it. Native types (coercing binds) and `Positional` (bind
/// failover) keep the general binder.
// Cost: O(k), k = length of `tc`.
pub(super) fn lean_type_ok(tc: &str) -> bool {
    let (base, smiley) = crate::runtime::types::strip_type_smiley(tc);
    matches!(smiley, None | Some(":D") | Some(":U"))
        && matches!(
            base,
            "Int" | "Str" | "Num" | "Bool" | "Rat" | "Real" | "Numeric" | "Cool" | "Any" | "Mu"
        )
}

/// The core container type `tc` names (`Positional:D`, `List`), which an
/// argument is seen to satisfy by its shape.
// Cost: O(k), k = length of `tc`.
pub(super) fn container_type(
    tc: &str,
) -> Option<crate::opcode::inline_param_admission::InlineParamAdmission> {
    use crate::opcode::inline_param_admission::InlineParamAdmission as Admission;
    Admission::of(tc).filter(|a| !matches!(a, Admission::Identity(_)))
}

/// A return spec a lean frame's finalize checks on the type's own name
/// (`finalize_planned_return`, which hands what `method_return_fast` does
/// not answer to the general return check): a [`lean_type_ok`] value type,
/// or a builtin aggregate or code type, which the general check also reads
/// from nothing but the name.
// Cost: O(k), k = length of `spec`.
pub(super) fn lean_return_type_ok(spec: &str) -> bool {
    let (base, smiley) = crate::runtime::types::strip_type_smiley(spec);
    lean_type_ok(spec)
        || (matches!(smiley, None | Some(":D") | Some(":U"))
            && matches!(
                base,
                "Map"
                    | "Hash"
                    | "List"
                    | "Array"
                    | "Seq"
                    | "Pair"
                    | "Positional"
                    | "Associative"
                    | "Callable"
                    | "Code"
                    | "Range"
                    | "Capture"
            ))
}

/// Whether `tc` is spelled like a plain nominal class name: no smiley, no
/// parameterization, no coercion, no definiteness or native lower-case form.
/// `lean_frame_eligible` then requires it to name a registered user class.
// Cost: O(k), k = length of `tc`.
pub(super) fn plain_class_name(tc: &str) -> bool {
    tc.chars().next().is_some_and(|c| c.is_ascii_uppercase())
        && tc
            .chars()
            .all(|c| c.is_ascii_alphanumeric() || matches!(c, '_' | '-' | ':'))
        && !tc.ends_with(':')
        && !tc.contains(":D")
        && !tc.contains(":U")
}

/// A parameter the lean binder binds: the plain invocant, the implicit
/// `*%_`, or an untyped, trait-less, required positional `$` scalar.
///
/// With `where_trusted`, a `where` clause is admitted too:
/// a guarded plan's guard decides it before every replay
/// (`vm_method_call_plan_where`), as the multi dispatch does before the full
/// binder trusts it. A regex match keeps the full binder: its `$/` is the
/// body's.
///
/// With `fills`, an optional parameter whose omitted value is a constant
/// (`$k = 2`, `$k?`) is admitted: the plan supplies that value
/// (`MethodCallPlan::fills`).
///
/// With `deferred`, so is one whose default the frame's prologue runs
/// (`MethodDef::default_prologue`).
// Cost: O(1).
pub(super) fn lean_param_ok_where(
    pd: &crate::ast::ParamDef,
    where_trusted: bool,
    fills: bool,
    deferred: bool,
) -> bool {
    if pd.is_invocant {
        return pd.implicit_invocant
            && pd.type_constraint.is_none()
            && pd.type_capture.is_none()
            && pd.traits.is_empty()
            && !pd.sigilless
            && !crate::runtime::raw_invocant::param_is_raw_invocant(pd);
    }
    if pd.slurpy && pd.name == "%_" {
        return true;
    }
    // A plain `@x`/`%x` binds the caller's container, admitted per call by
    // `lean_args_ok` (`light_aggregate_arg_admitted`).
    if crate::opcode::FastParamCheck::light_aggregate_sigil(pd).is_some()
        || crate::opcode::FastParamCheck::typed_aggregate(pd).is_some()
        || (deferred
            && (crate::opcode::FastParamCheck::defaulted_aggregate_sigil(pd).is_some()
                || crate::opcode::FastParamCheck::is_defaulted_code(pd)))
    {
        return true;
    }
    // `@x is copy`: an Array of the frame's own (`copied_array_value`).
    if fills && crate::opcode::FastParamCheck::is_copied_array(pd) {
        return true;
    }
    !pd.name.is_empty()
        && !pd
            .name
            .starts_with(['@', '%', '&', '!', '.', '^', ':', '$'])
        && !pd.declares_self_lexical()
        && !pd.named
        && !pd.slurpy
        && !pd.double_slurpy
        && !pd.sigilless
        && !pd.onearg
        && !pd.does_target
        && !pd.block_param
        && ((!pd.optional_marker && pd.default.is_none())
            || (fills && CompiledFunction::const_fill_for_param(pd).is_some())
            || (deferred && pd.default.is_some()))
        && pd.type_constraint.as_deref().is_none_or(|tc| {
            lean_type_ok(tc)
                || plain_class_name(tc.strip_suffix(":D").unwrap_or(tc))
                || super::vm_method_identity_coercion::is_identity_coercion_param(pd)
        })
        && !pd.is_type_only()
        && pd.type_capture.is_none()
        && pd.literal_value.is_none()
        && pd.sub_signature.is_none()
        && pd.outer_sub_signature.is_none()
        && pd.code_signature.is_none()
        && (pd.where_constraint.is_none() || (where_trusted && !pd.where_is_regex_match()))
        && pd.shape_constraints.is_none()
        && pd.traits.is_empty()
        && pd.trait_args.is_empty()
}

/// An optional, untyped, trait-less attributive named parameter (`:$!x`,
/// `:@!x`, `:%!x`, or the public `.` twigil), without a default or with one
/// that is a constant or a type name: the shape the fast-path gate admits
/// (`named_param_fast_eligible`) and the fast binders' shared named arm binds
/// (`bind_named_param_fast`). An omitted type name is admitted per call
/// (`Interpreter::phase_step_lean_args_ok`).
// Cost: O(p), p = parameters.
pub(crate) fn lean_attributive_named_ok(
    def: &crate::runtime::MethodDef,
    idx: usize,
    pd: &crate::ast::ParamDef,
) -> bool {
    pd.named
        && crate::value::attr_twigil_base(&pd.name).is_some()
        && Interpreter::named_param_fast_match_key(pd).is_some()
        && !pd.required
        && (pd.default.is_none()
            || def.attributive_fill(idx).is_some()
            || super::vm_type_default_param::type_default_site(def, idx).is_some())
        && pd.type_constraint.is_none()
        && pd.type_capture.is_none()
        && pd.where_constraint.is_none()
        && pd.sub_signature.is_none()
        && pd.outer_sub_signature.is_none()
        && pd.code_signature.is_none()
        && pd.literal_value.is_none()
        && pd.shape_constraints.is_none()
        && pd.traits.is_empty()
        && pd.trait_args.is_empty()
        && !pd.slurpy
        && !pd.double_slurpy
        && !pd.sigilless
        && !pd.is_invocant
}

/// An optional, trait-less, non-attributive named scalar parameter
/// (`:$x`, `Bool :$x = True`) a planned method call's lean frame binds
/// through the fast binders' shared named arm (`bind_named_param_fast`).
/// Untyped and default-less, or with a precomputed plan
/// (`MethodDef::named_fast`) whose constant default (if any) is already
/// checked; a computed default keeps the general binder, which runs it,
/// unless the frame's own prologue does (`deferred`).
// Cost: O(1) after the def's named plans are built.
pub(super) fn lean_plain_named_ok(
    def: &crate::runtime::MethodDef,
    idx: usize,
    pd: &crate::ast::ParamDef,
    deferred: bool,
) -> bool {
    // A plain `:@x`/`:%x`: bound to the supplied container itself when the
    // per-call check admits it (`named_param_fast_eligible`). A required one
    // (`:@x!`) too: that check admits a call only when it supplies the key,
    // and the general binder raises the error for one that does not.
    // A plain `:&x` likewise.
    if crate::opcode::FastParamCheck::plain_named_sigil(pd) == Some('&') {
        return pd.default.is_none() || deferred;
    }
    if crate::vm::vm_call_eligibility::plain_aggregate_named_key(pd).is_some() {
        return !pd.is_invocant
            && (pd.default.is_none() || deferred)
            && (pd.type_constraint.is_none()
                || crate::opcode::FastParamCheck::typed_named_aggregate(pd).is_some())
            && pd.type_capture.is_none()
            && pd.where_constraint.is_none()
            && pd.sub_signature.is_none()
            && pd.outer_sub_signature.is_none()
            && pd.code_signature.is_none()
            && pd.literal_value.is_none()
            && pd.shape_constraints.is_none()
            && crate::vm::vm_call_eligibility::named_traits_fast_ok(pd)
            && !pd.onearg;
    }
    pd.named
        && !pd.is_invocant
        && !pd.name.is_empty()
        && !pd
            .name
            .starts_with(['@', '%', '&', '!', '.', '^', ':', '$'])
        && crate::value::attr_twigil_base(&pd.name).is_none()
        && Interpreter::named_param_fast_match_key(pd) == Some(pd.name.as_str())
        // A required one (`:$x!`) too: `lean_args_ok` admits a call only
        // when it supplies the key (`named_param_fast_eligible`), and the
        // general binder raises the error for one that does not.
        && !(pd.required && pd.default.is_some())
        && !pd.declares_self_lexical()
        && !pd.slurpy
        && !pd.double_slurpy
        && !pd.sigilless
        && !pd.onearg
        && !pd.does_target
        && !pd.block_param
        && !pd.is_type_only()
        && pd.type_capture.is_none()
        && pd.literal_value.is_none()
        && (pd.sub_signature.is_none()
            || crate::vm::vm_call_eligibility::named_alias_inner(pd).is_some())
        && pd.outer_sub_signature.is_none()
        && pd.code_signature.is_none()
        && pd.where_constraint.is_none()
        && pd.shape_constraints.is_none()
        && crate::vm::vm_call_eligibility::named_traits_fast_ok(pd)
        && match def.named_fast(idx) {
            Some(plan) => {
                pd.default.is_none()
                    || deferred
                    || plan.fill.is_some()
                    || super::vm_type_default_param::type_default_site(def, idx).is_some()
            }
            None => {
                (pd.default.is_none() || deferred)
                    && (pd.type_constraint.is_none() || def.user_typed(idx))
            }
        }
}

/// The values the omitted trailing positional parameters of `def` bind in a
/// call with these arguments, in parameter order: a function of the argument
/// count, which a plan's key fixes. `None` when one has no constant value.
// Cost: O(a + p), a = arguments, p = parameters.
pub(super) fn omitted_positional_fills(
    def: &crate::runtime::MethodDef,
    args: &[Value],
) -> Option<Box<[Value]>> {
    let given = args.iter().filter(|a| !a.is_string_pair_value()).count();
    def.param_defs
        .iter()
        .filter(|pd| !pd.is_invocant && !pd.named && !pd.is_variadic())
        .skip(given)
        .map(CompiledFunction::const_fill_for_param)
        .collect()
}
