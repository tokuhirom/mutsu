//! What a call of a routine needs from its frame: the routine's half of
//! [`FrameNeeds`] (ADR-23784 D1). The body's half is
//! `CompiledCode::frame_needs`; the traits, the signature and the return spec
//! are classified here, next to the light binders whose reach the signature
//! bits describe.

use super::vm_call_eligibility::{is_plain_scalar_param_name, light_named_copy_param};
use super::*;
use crate::ast::ParamDef;
use crate::opcode::frame_needs::FrameNeeds;

/// Everything a call of `cf` needs from its frame.
// Cost: O(1) after the first call per routine, O(n + p) for that one, n = ops
// of the body, p = parameters.
#[inline]
pub(super) fn routine_frame_needs(cf: &CompiledFunction) -> FrameNeeds {
    cf.frame_needs_memo
        .get_or_init(|| compute_routine_frame_needs(cf))
}

// Cost: O(n + p), n = ops of the body, p = parameters.
fn compute_routine_frame_needs(cf: &CompiledFunction) -> FrameNeeds {
    let cached_return = cf.return_type.is_none() || fast_return_spec_ok(cf);
    let light_return = cached_return
        || cf
            .return_type
            .as_deref()
            .is_none_or(crate::vm::vm_call_light::is_fast_return_type_name)
        || cf.return_definite_const.is_some();
    let mut needs = cf
        .code
        .frame_needs()
        // Refused by every short path (ADR-23784 D6).
        .with_if(
            crate::opcode::frame_needs::full_frames(),
            FrameNeeds::CALLER_FRAME,
        )
        .with_if(cf.is_rw, FrameNeeds::RW_RESULT)
        .with_if(cf.is_raw, FrameNeeds::RAW_RESULT)
        .with_if(cf.is_cached, FrameNeeds::CACHED)
        .with_if(cf.has_inner_subs, FrameNeeds::OWN_ROOT)
        .with_if(
            cf.has_inner_subs && !cf.inner_subs_are_closures,
            FrameNeeds::REGISTERS_DECL,
        )
        .with_if(!cached_return, FrameNeeds::RETURN_UNCACHED)
        .with_if(!light_return, FrameNeeds::RETURN_GENERAL)
        .with_if(cf.empty_sig, FrameNeeds::EMPTY_SIGNATURE)
        .with_if(!cf.param_defs.is_empty(), FrameNeeds::PARAMS)
        .with_if(!cf.params.is_empty(), FrameNeeds::PLACEHOLDER_PARAMS)
        .with_if(
            cf.param_local_slots.is_none(),
            FrameNeeds::PARAM_SLOTS_UNKNOWN,
        )
        .with_if(
            super::vm_light_named_slurpy::has_light_named_slurpy(cf),
            FrameNeeds::PARAM_NAMED_SLURPY,
        );
    for (i, pd) in cf.param_defs.iter().enumerate() {
        needs = needs
            .with(positional_param_needs(cf, i, pd))
            .with_if(!named_plan_binds(cf, i, pd), FrameNeeds::PARAM_UNPLANNED);
    }
    needs
}

/// What binding parameter `i` (`pd`) on the positional-light path needs.
// Cost: O(t + d), t = traits, d = the length of the type name.
fn positional_param_needs(cf: &CompiledFunction, i: usize, pd: &ParamDef) -> FrameNeeds {
    if pd.named {
        return FrameNeeds::PARAM_NAMED
            .with_if(pd.where_constraint.is_some(), FrameNeeds::PARAM_WHERE)
            .with_if(
                pd.where_constraint.is_some()
                    && !crate::opcode::positional_prologue::named_where_deferrable(
                        &cf.param_defs,
                        i,
                    ),
                FrameNeeds::PARAM_WHERE_GENERAL,
            );
    }
    let planned_aggregate = i < 64 && cf.aggregate_positional_params & (1u64 << i) != 0;
    let bindable =
        // A plain trailing `*@r`/`*%o`/`|c` is packed into its container before the
        // bind (`pack_light_slurpies`).
        (!pd.slurpy
            || (planned_aggregate
                && cf
                    .param_local_slots
                    .as_ref()
                    .is_some_and(|slots| slots.len() == cf.param_defs.len())))
        && !pd.double_slurpy
        && pd.code_signature.is_none()
        // A sigilless `\x` binds through `vm_call_light_sigilless.rs`
        // (#17335).
        && (!pd.sigilless
            || (pd.slurpy && planned_aggregate)
            || (i < 64 && crate::vm::vm_call_light_sigilless::light_sigilless_param_ok(pd)))
        && !pd.is_invocant
        // ADR-0109: a `$`-scalar whose only trait is `rw` is admitted here;
        // whether THIS call's argument can be aliased is
        // `positional_light_rw_args_admitted`'s answer. `is copy` on one binds
        // by value and stays writable. Every other trait keeps the general
        // binder.
        && (pd.no_traits()
            || (!pd.does_target
                && pd.traits.len() == 1
                && (pd.traits[0] == "rw" || pd.traits[0] == "copy")
                && is_plain_scalar_param_name(&pd.name))
            // `$x is raw` binds as `\x` does (`vm_call_light_raw.rs`).
            || (i < 64 && crate::vm::vm_call_light_raw::light_raw_param_ok(pd)))
        && pd.sub_signature.is_none()
        // A typed `&` parameter (`Int &x`) constrains the passed routine's
        // RETURN type, which only the general binder checks.
        && !(pd.name.starts_with('&') && pd.type_constraint.is_some())
        // A `::T` capture is bound by the general binder (#7984).
        && pd.captured_type_name().is_none()
        // A plain `@x`/`%x` binds the caller's container itself
        // (`light_aggregate_sigil`), and so does one of a plain element type
        // (`typed_aggregate`); every other `@`/`%` shape -- defaulted, twigilled, `is copy` -- keeps the general binder.
        && (!pd.name.starts_with(['@', '%']) || planned_aggregate)
        // `$*x`, and the topic (used implicitly by regex, ff, etc.).
        && !pd.name.starts_with('*')
        && pd.name != "_"
        // An attributive parameter (`$!x`/`$.x`, #8452) binds `self`'s
        // attribute cell (`mirror_attributive_params_to_cell`).
        && crate::runtime::Interpreter::attr_twigil_base(&pd.name).is_none();

    let mut needs = FrameNeeds::NONE
        .with_if(!bindable, FrameNeeds::PARAM_NOT_POSITIONAL_LIGHT)
        .with_if(pd.where_constraint.is_some(), FrameNeeds::PARAM_WHERE)
        .with_if(
            pd.where_constraint.is_some()
                && !crate::opcode::positional_prologue::positional_where_deferrable(
                    &cf.param_defs,
                    i,
                ),
            FrameNeeds::PARAM_WHERE_GENERAL,
        )
        .with_if(
            pd.where_constraint.is_some() && pd.where_is_regex_match(),
            FrameNeeds::PARAM_WHERE_MATCH,
        );
    if let Some(tc) = pd.type_constraint.as_deref()
        && !crate::vm::vm_call_light::is_fast_type_name(tc)
        // A plain user type is checked through the routine's own cache
        // (ADR-22584 §2.4).
        && !light_nominal_param_ok(cf, i)
        // The admission of an `@x`/`%x` checks its element type.
        && !(planned_aggregate && crate::opcode::FastParamCheck::typed_aggregate(pd).is_some())
    {
        // A plain type name (a subset, a user class; ADR-18580 D2), with or
        // without a smiley, that a multi dispatch checks for its winner.
        let (base, _) = crate::runtime::types::strip_type_smiley(tc);
        needs = needs.with(
            if !base.is_empty() && !base.contains([':', '(', '[', '{']) {
                FrameNeeds::PARAM_TYPE_BY_DISPATCH
            } else {
                FrameNeeds::PARAM_NOT_POSITIONAL_LIGHT
            },
        );
    }
    // An internal or anonymous parameter (`__ANON_STATE#`, `__subsig__`). A
    // nameless one typed with a core type (`multi f(Numeric:D $n, Num)`) binds
    // nothing a body can name, and the light check matches the general one.
    let core_type_only = || {
        pd.is_type_only()
            && pd.type_constraint.as_deref().is_some_and(|tc| {
                crate::opcode::FastParamType::of(crate::opcode::TypeSmiley::split(tc).0).is_some()
            })
    };
    if pd.name.starts_with("__") && !core_type_only() {
        // A literal (`multi f(0)`) or a nameless parameter of any other type
        // is the dispatch's to check.
        needs = needs.with(if pd.is_literal() || pd.is_type_only() {
            FrameNeeds::PARAM_NAMELESS
        } else {
            FrameNeeds::PARAM_NOT_POSITIONAL_LIGHT
        });
    }
    needs
}

/// Whether the light named-call plan binds parameter `i` (`pd`), in a
/// signature that is all-named or mixed.
// Cost: O(t + d), t = traits, d = parameters in a rename chain.
fn named_plan_binds(cf: &CompiledFunction, i: usize, pd: &ParamDef) -> bool {
    // A `$self` parameter binds the reserved `LEX_SELF` lexical, which the
    // light named bind (keyed by the parameter's own name) cannot reach.
    if pd.declares_self_lexical() {
        return false;
    }
    // A plain `*@r` or `*%o`, whose container the light bind fills when
    // the call's arguments admit it (`named_light_aggregate_args_admitted`,
    // `light_named_slurpy_args_admitted`).
    if light_plan_fills_slurpy(cf, i) {
        return true;
    }
    // A named default the light plan binds itself: a rename's
    // constant, or one its prologue evaluates in the callee frame.
    let planned_default = light_named_default_planned(cf, i, pd);
    // A named parameter may carry a fast type and a constant
    // default: `NamedFast` is the plan the method fast path uses
    // for exactly that shape, and the light bind below applies it.
    let named_fast = if pd.named {
        crate::runtime::named_fast_fill(pd)
    } else {
        None
    };
    // A named parameter of a user type, answered per call
    // (`light_nominal_named_args_admitted`).
    let nominal = pd.named && light_nominal_param_ok(cf, i);
    // A `where` clause has bits of its own (`positional_param_needs`).
    let common = !pd.slurpy
        && !pd.double_slurpy
        && (pd.default.is_none()
            || named_fast.as_ref().is_some_and(|fill| fill.is_some())
            // A default that is an earlier parameter (`:$t = $n`)
            // binds that slot's value, checked like a passed one.
            || (named_fast.is_some()
                && matches!(
                    cf.named_call_plan.as_deref().and_then(|plan| plan.params.get(i)),
                    Some(crate::opcode::LightParamBind::Named(npb))
                        if npb.fill_from_slot.is_some()
                ))
            || planned_default)
        && pd.code_signature.is_none()
        // A positional `\x` binds a value or the caller's `@`/`%` itself,
        // answered per call (`named_light_aggregate_args_admitted`).
        && (!pd.sigilless
            || (i < 64 && crate::vm::vm_call_light_sigilless::light_sigilless_param_ok(pd)))
        && !pd.is_invocant
        // A `::T` capture has to be BOUND, which only the general
        // binder does. It used to be excluded by the
        // `is_fast_type_name` test below, because the capture lived
        // in `type_constraint` as `"::T"`; now it is its own field
        // and the gate has to name it (#7984).
        && pd.captured_type_name().is_none()
        // A plain named `$` scalar may be `is copy`: the light bind
        // gives it its own container (`light_named_copy_value`).
        && (pd.no_traits() || light_named_copy_param(pd))
        // An attributive parameter (`$!x`/`$.x`/`:$!x`, #8452)
        // binds straight to `self`'s attribute cell, which only
        // the general binder's post-bind mirror step performs
        // (`mirror_attributive_params_to_cell`, called from
        // `call_compiled_function_named_inner`). Excluded here so
        // such a sub always takes that path.
        && crate::runtime::Interpreter::attr_twigil_base(&pd.name).is_none();
    if !common {
        return false;
    }
    // The general binder does not enforce a named parameter's type
    // after a positional slurpy; the light bind would (#23313).
    if pd.named
        && pd.type_constraint.is_some()
        && cf
            .named_call_plan
            .as_deref()
            .is_some_and(|plan| plan.array_slurpy)
    {
        return false;
    }
    if pd.named {
        // Named aggregate destructuring (`:@a [$first, *@rest]`)
        // needs the general binder to unpack the value. The light
        // named plan only binds alias leaves to the whole value,
        // which would make every destructured scalar see the
        // original array and would skip inner slurpies.
        // A typed, copied or destructured container parameter also
        // needs the general binder.
        // A dynamic named parameter (`:$*x`) must be published
        // where a callee's `$*x` lookup finds it, which only the
        // general binder does -- as for a positional `$*x` below.
        // A plain rename (`:color(:$colour)`) is no destructuring:
        // the named plan binds its scalar leaves to the value
        // (`NamedParamBind::rename`).
        (pd.type_constraint.is_none()
            || named_fast.is_some()
            || nominal
            || crate::opcode::FastParamCheck::typed_named_aggregate(pd).is_some())
            && (pd.sub_signature.is_none()
                || is_plain_scalar_rename(pd)
                // A typed required rename (`UInt:D :degree(:$d)!`):
                // `named_fast` plans its type check.
                || (named_fast.is_some() && plain_scalar_rename_chain(pd, true))
                || planned_default)
            // A plain `:@x`/`:%x`/`:&x` binds the container or code it is
            // given (`light_named_aggregates_admitted` per call).
            && (!pd.name.starts_with(['@', '%', '&', '*'])
                || crate::vm::vm_light_aggregate_params::is_light_named_aggregate(pd))
    } else {
        // Positional params in a mixed signature: the
        // positional-light constraints (see
        // `is_positional_light_call_eligible`).
        !pd.optional_marker
            && pd.sub_signature.is_none()
            && (pd
                .type_constraint
                .as_deref()
                .is_none_or(crate::vm::vm_call_light::is_fast_type_name)
                // A user type or a core container type, answered per
                // call (`light_nominal_named_args_admitted`).
                || light_nominal_param_ok(cf, i)
                || crate::opcode::FastParamCheck::typed_aggregate(pd).is_some())
            // A plain `@x`/`%x` binds the caller's container when
            // the call's argument admits it
            // (`named_light_aggregate_args_admitted`).
            && (!pd.name.starts_with(['@', '%'])
                || crate::opcode::FastParamCheck::light_aggregate_sigil(pd).is_some()
                || crate::opcode::FastParamCheck::typed_aggregate(pd).is_some())
            // A plain `&c` binds its Callable into the sigiled
            // slot, checked as `ImplicitCallable`; a typed one
            // (`Int &x`) constrains the routine's return type,
            // which only the general binder checks.
            && !(pd.name.starts_with('&') && pd.type_constraint.is_some())
            && !pd.name.starts_with("__")
            && !pd.name.starts_with('*')
            && pd.name != "_"
    }
}

/// Whether the fast path may serve `cf`'s declared return type: one that
/// names nothing an activation binds (`return_spec_capture_free`,
/// ADR-21102 §2.1), so the routine's per-generation cache resolves it,
/// declared in a package the routine itself names (the full path falls
/// back to the caller's package otherwise). The check itself runs in
/// [`crate::runtime::Interpreter::finish_fast_return`].
// Cost: O(1).
#[inline]
pub(super) fn fast_return_spec_ok(cf: &CompiledFunction) -> bool {
    cf.return_spec_capture_free
        && !cf.package.is_empty()
        && !cf.package_is_routine_scoped()
        // A type a block of the unit declares beside the routine's own: the
        // full path checks in the routine's scope (#23541).
        && !cf.code.unit_hidden_lexicals.as_ref().is_some_and(|hidden| {
            cf.return_type.as_deref().is_some_and(|spec| {
                Symbol::lookup(crate::type_smiley::strip_type_smiley(spec))
                    .is_some_and(|sym| hidden.contains(&sym))
            })
        })
}

/// Whether named parameter `pd` is a plain rename onto scalar variables:
/// `:color(:$colour)`, `:color($c)`, or a chain of them
/// (`:m(:matrix(:$c))`), with no type, default, `where`, trait or
/// destructuring anywhere in it. The light named bind handles exactly
/// that shape (`NamedParamBind::rename`); anything else in a
/// sub-signature needs the general binder.
// Cost: O(d), d = parameters in the rename chain.
/// Whether the light named-call plan binds `pd`'s (= `cf.param_defs[i]`'s)
/// default itself beyond `NamedFast`'s constants: a plain rename's constant
/// (`:tol(:$t) = 1e-15`), or a default its prologue runs in the callee frame
/// (`:$t = 2 * $eps`), whose compiled chunk the call needs.
// Cost: O(1).
fn light_named_default_planned(cf: &CompiledFunction, i: usize, pd: &ParamDef) -> bool {
    use crate::param_code::ParamCode;
    let Some(crate::opcode::LightParamBind::Named(npb)) = cf
        .named_call_plan
        .as_deref()
        .and_then(|plan| plan.params.get(i))
    else {
        return false;
    };
    (npb.rename && npb.fill.is_some())
        || (npb.deferred
            && pd
                .code
                .chunks()
                .is_some_and(|chunks| chunks.default_chunk.is_some()))
}

/// Whether parameter `i` is a `*@r` or a `*%o` the light named-call plan fills.
// Cost: O(1).
fn light_plan_fills_slurpy(cf: &CompiledFunction, i: usize) -> bool {
    matches!(
        cf.named_call_plan
            .as_deref()
            .and_then(|plan| plan.params.get(i)),
        Some(
            crate::opcode::LightParamBind::NamedSlurpy { .. }
                | crate::opcode::LightParamBind::ArraySlurpy { .. }
        )
    )
}

fn is_plain_scalar_rename(pd: &ParamDef) -> bool {
    plain_scalar_rename_chain(pd, false)
}

/// [`is_plain_scalar_rename`], except that the outermost parameter may carry
/// a type when `outer_typed_ok`: the light named-call plan checks a supplied
/// value against it (`NamedParamBind::typed`) before binding the leaves.
// Cost: O(d), d = parameters in the rename chain.
fn plain_scalar_rename_chain(pd: &ParamDef, outer_typed_ok: bool) -> bool {
    fn plain(p: &ParamDef) -> bool {
        p.type_constraint.is_none()
            && p.default.is_none()
            && p.where_constraint.is_none()
            && p.no_traits()
            && !p.slurpy
            && !p.double_slurpy
            && !p.optional_marker
            && !p.sigilless
            && !p.is_invocant
            && p.code_signature.is_none()
            && p.captured_type_name().is_none()
            && p.outer_sub_signature.is_none()
    }
    pd.named_alias
        && (outer_typed_ok || pd.type_constraint.is_none())
        && pd.default.is_none()
        // `:x($r) ($a, $b)` also destructures the value.
        && pd.outer_sub_signature.is_none()
        && pd.sub_signature.as_ref().is_some_and(|sub| {
            sub.len() == 1
                && sub.iter().all(|p| {
                    plain(p)
                        && match &p.sub_signature {
                            // A further rename level of the chain.
                            Some(_) => p.named && is_plain_scalar_rename(p),
                            // The leaf: a plain `$` variable, whose name
                            // the AST keeps without its sigil.
                            None => {
                                !p.name.is_empty()
                                    && !p
                                        .name
                                        .starts_with(['@', '%', '&', '*', '!', '.', ':', '$'])
                                    && crate::runtime::Interpreter::attr_twigil_base(&p.name).is_none()
                            }
                        }
                })
        })
}

/// Whether parameter `i` of `cf` is a [`FastParamCheck::Nominal`]
/// the light binder may check through the routine's parameter type cache:
/// every typed parameter of the routine names nothing an activation binds
/// (`CompiledCode::param_types_capture_free`, ADR-22584 §2.1), and
/// `MUTSU_TYPE_SITE_CACHE=off` is not set (§2.8).
///
/// [`FastParamCheck::Nominal`]: crate::opcode::FastParamCheck::Nominal
// Cost: O(1).
fn light_nominal_param_ok(cf: &CompiledFunction, i: usize) -> bool {
    cf.code.param_types_capture_free
        && matches!(
            cf.param_fast_types.get(i),
            Some(crate::opcode::FastParamCheck::Nominal { .. })
        )
        && super::vm_call_light_nominal::type_site_cache_enabled()
}
