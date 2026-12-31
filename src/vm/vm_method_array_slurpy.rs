//! An explicit positional slurpy (`*@args`) on the method fast binder
//! (ADR-22989 N2).
//!
//! Every call of a method declaring `*@args` went through the general binder
//! (about 28k instructions). Math::NIntegrate evaluates its integrand through
//! `multi method eval(*@args, :$derivative-signs)` once per sample point.
//!
//! The general binder flattens the remaining positional arguments into a
//! fresh Array whose elements are the values, read through any container, so
//! nothing the body does to `@args` reaches the caller. That is reproduced
//! here with the same flattening (`flatten_into_slurpy`, `slurpy_item`) when
//! no argument needs the VM to be read: a call passing a `Seq`, a lazy list,
//! a `Range`, a `Hash`, a `Slip` or a nested un-itemized list keeps the
//! general binder.
//!
//! The light call of a sub packs its slurpies the same way
//! (`Interpreter::pack_light_slurpies`).

use super::*;
use std::sync::atomic::Ordering::Relaxed;

/// Whether `pd` is a plain positional slurpy the fast binder fills: `*@x`
/// with no type, `where`, sub-signature or trait.
// Cost: O(1).
pub(crate) fn method_array_slurpy_light(pd: &crate::ast::ParamDef) -> bool {
    pd.slurpy
        && !pd.double_slurpy
        && !pd.onearg
        && !pd.sigilless
        && !pd.named
        && !pd.is_invocant
        && !pd.does_target
        && pd.name.starts_with('@')
        && pd
            .name
            .as_bytes()
            .get(1)
            .is_some_and(|b| b.is_ascii_alphabetic())
        && pd.type_constraint.is_none()
        && pd.type_capture.is_none()
        && pd.where_constraint.is_none()
        && pd.sub_signature.is_none()
        && pd.outer_sub_signature.is_none()
        && pd.code_signature.is_none()
        && pd.shape_constraints.is_none()
        && pd.literal_value.is_none()
        && pd.default.is_none()
        && pd.traits.is_empty()
        && pd.trait_args.is_empty()
}

/// Whether every positional argument past the `lead` ones the ordinary
/// positional parameters take can be flattened without running code (see the
/// module docs).
// Cost: O(a + e), a = arguments, e = elements of the array arguments.
pub(crate) fn array_slurpy_args_light(lead: usize, args: &[Value]) -> bool {
    args.iter()
        .map(Value::unwrap_varref)
        .filter(|a| !a.is_string_pair_value())
        .skip(lead)
        .all(|a| {
            if a.as_array().is_some() {
                // Rejects a shaped or lazy array.
                crate::vm::vm_light_aggregate_params::light_aggregate_arg_admitted('@', a)
                    && matches!(a.view(), ValueView::Array(items, _) if items.iter().all(flat_value))
            } else {
                flat_value(a)
            }
        })
}

/// A value a slurpy stores as one element: a scalar, an object, an itemized
/// array, or a container holding one of these.
// Cost: O(1).
fn flat_value(v: &Value) -> bool {
    match v.view() {
        ValueView::Int(_)
        | ValueView::BigInt(_)
        | ValueView::Num(_)
        | ValueView::Rat(..)
        | ValueView::Str(_)
        | ValueView::Bool(_)
        | ValueView::Package(_) => true,
        // An object that iterates is flattened, through its own `iterator`
        // (`Interpreter::iterable_instance_list`).
        ValueView::Instance { .. } => !v.is_iterable_instance(),
        ValueView::Array(_, kind) => kind.is_itemized(),
        ValueView::ContainerRef(_) => {
            let held = v.deref_container();
            !held.is_container_ref() && flat_value(&held)
        }
        _ => false,
    }
}

/// `args` without the synthetic callsite-line Pair that may end them.
// Cost: O(1).
fn without_line_marker(args: &[Value]) -> &[Value] {
    match args.split_last() {
        Some((last, rest)) if Interpreter::is_callsite_line_marker(last) => rest,
        _ => args,
    }
}

/// Whether `+@x` can take `args` without running code: scalars, objects that do
/// not iterate, and arrays that are neither shaped nor lazy. A lone array gives
/// its elements, so those are checked too.
// Cost: O(a + e), a = arguments, e = elements of a lone array argument.
pub(crate) fn onearg_slurpy_args_light(args: &[Value]) -> bool {
    let item = |v: &Value| {
        flat_value(v) || crate::vm::vm_light_aggregate_params::light_aggregate_arg_admitted('@', v)
    };
    match without_line_marker(args) {
        [one] => {
            let one = one.unwrap_varref();
            item(one)
                && match one.view() {
                    ValueView::Array(items, kind) if !kind.is_itemized() => items
                        .iter()
                        .all(|v| flat_value(v) || matches!(v.view(), ValueView::Array(..))),
                    _ => true,
                }
        }
        args => args
            .iter()
            .map(Value::unwrap_varref)
            .all(|v| !v.is_string_pair_value() && item(v)),
    }
}

/// Whether the specializing tier may compile `cc` now.
// Cost: O(1).
#[cfg(feature = "jit")]
fn spec_settled(cc: &CompiledCode) -> bool {
    cc.jit.spec.settled()
}

/// Without the JIT no method's feedback settles.
// Cost: O(1).
#[cfg(not(feature = "jit"))]
fn spec_settled(_: &CompiledCode) -> bool {
    false
}

impl Interpreter {
    /// The arguments of a call of `plan`'s method, whose `*@x` alone keeps it
    /// off the lean frame (`MethodCallPlan::lean_but_slurpy`), with the
    /// surplus positional ones packed into the Array `*@x` binds: the lean
    /// frame and a compiled body bind that like any `@x` argument. The named
    /// arguments follow it. `None` when an ordinary parameter is left out,
    /// or when `args` were not admitted ([`array_slurpy_args_light`]).
    // Cost: O(a + e), a = arguments, e = elements of the array arguments.
    pub(super) fn pack_method_slurpy(
        &mut self,
        plan: &super::vm_method_call_plan::MethodCallPlan,
        args: &[Value],
    ) -> Option<Vec<Value>> {
        let lead = plan.array_slurpy?;
        let slurpy = plan.def.param_defs.iter().find(|pd| pd.slurpy)?;
        debug_assert!(array_slurpy_args_light(lead, args));
        let mut packed = Vec::with_capacity(lead + 1);
        let mut positional = args.iter().enumerate();
        while packed.len() < lead {
            let (_, arg) = positional.find(|(_, a)| !a.is_string_pair_value())?;
            packed.push(arg.clone());
        }
        let rest = positional.next().map_or(args.len(), |(i, _)| i);
        let bare = self.dispatch.call_site_bare_args.positional && slurpy.elems_exposed;
        packed.push(self.bind_array_slurpy(&args[rest..], bare));
        packed.extend(args.iter().filter(|a| a.is_string_pair_value()).cloned());
        Some(packed)
    }

    /// [`Self::try_planned_method_spec`] for a plan off the lean frame only
    /// for its `*@x`. A body that stops keeps the Array it ran with for the
    /// frame (`SpecResume::packed_args`).
    // Cost: as that one, plus `pack_method_slurpy` when a body may run.
    pub(super) fn try_slurpy_method_spec(
        &mut self,
        (plan, method_sym): (&super::vm_method_call_plan::MethodCallPlan, Symbol),
        target: &Value,
        args: &[Value],
        resume: &mut Option<Box<super::vm_spec_run::SpecResume>>,
    ) -> Option<Result<Value, RuntimeError>> {
        let may_run = match plan.spec.get() {
            Some(body) => body.is_some_and(|body| !body.disabled.load(Relaxed)),
            None => plan.def.compiled_code.as_deref().is_some_and(spec_settled),
        };
        if !may_run {
            return None;
        }
        let packed = self.pack_method_slurpy(plan, args)?;
        let done = self.run_planned_method_spec(
            (plan, method_sym),
            target,
            &packed,
            &mut None,
            (resume, None),
        );
        if let Some(resume) = resume {
            resume.packed_args = Some(packed);
        }
        done
    }

    /// The Array `+@x` binds: the elements of a lone array argument, else the
    /// arguments as they are. Only for arguments [`onearg_slurpy_args_light`]
    /// admitted.
    // Cost: O(a), a = arguments, or the elements of a lone array argument.
    pub(crate) fn bind_onearg_slurpy(&mut self, args: &[Value]) -> Value {
        let mut items: Vec<Value> = match without_line_marker(args) {
            [one] => match one.unwrap_varref().view() {
                ValueView::Array(items, kind) if !kind.is_itemized() => items.to_vec(),
                _ => vec![one.unwrap_varref().clone()],
            },
            args => args.iter().map(|v| v.unwrap_varref().clone()).collect(),
        };
        for item in &mut items {
            if item.is_container_ref() || item.is_nil() || item.needs_element_itemization() {
                let held = std::mem::replace(item, Value::NIL);
                *item = crate::runtime::types::read_assigned_slurpy_item(held);
            }
        }
        Value::real_array(items)
    }

    /// The Array `**@x` binds: every positional argument of `args` as one
    /// element, a Slip's elements in its place.
    // Cost: O(a + e), a = arguments, e = elements of the Slips.
    pub(crate) fn bind_lol_slurpy(&mut self, args: &[Value]) -> Value {
        let mut items = Vec::with_capacity(args.len());
        for arg in args {
            let arg = crate::runtime::types::unwrap_varref_value(arg.clone());
            if let ValueView::Slip(slipped) = arg.view() {
                items.extend(slipped.iter().cloned());
            } else if !arg.is_string_pair_value() {
                items.push(arg);
            }
        }
        let items = items.into_iter().map(|v| match v.is_nil() {
            true => Value::package(crate::symbol::wk::any()),
            false => v.itemize_for_element_store(),
        });
        Value::real_array(items.collect())
    }

    /// The Array `*@x` binds: the positional arguments of `args`, flattened
    /// as the general binder does. Only for arguments
    /// [`array_slurpy_args_light`] admitted.
    // Cost: O(a + e), a = arguments, e = elements of the array arguments.
    ///
    /// `bare` asks for bare elements (#23118): the call passes only bare
    /// values, and the body may observe it (`ParamDef::elems_exposed`).
    pub(crate) fn bind_array_slurpy(&mut self, args: &[Value], bare: bool) -> Value {
        let bare = bare && crate::runtime::callback_containers::all_bare_scalars(args);
        let held = |arg: &Value| {
            arg.unwrap_varref()
                .as_array()
                .map_or(1, |(data, _)| data.len())
        };
        let mut items = Vec::with_capacity(args.iter().map(held).sum());
        for arg in args {
            let arg = arg.unwrap_varref();
            if !arg.is_string_pair_value() {
                crate::runtime::types::flatten_into_slurpy(std::slice::from_ref(arg), &mut items);
            }
        }
        for item in &mut items {
            if item.is_container_ref() || item.is_hash_entry_ref_value() {
                let held = std::mem::replace(item, Value::NIL);
                *item = crate::runtime::types::read_slurpy_item(held);
            }
        }
        if bare {
            items = items.into_iter().map(Value::bound_element).collect();
        }
        Value::real_array(items)
    }
}
