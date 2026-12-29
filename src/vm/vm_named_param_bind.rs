//! The fast binders' named-parameter arm: one implementation shared by the
//! general fast binder (`call_compiled_method_fast_in_unit`), the lean frame
//! (`vm_method_lean_frame`) and the bind-only construction phase step
//! (`runtime::ctor_phase_bind_only`).
//!
//! A named parameter the fast-path gate admitted (`named_param_fast_eligible`:
//! a plain readonly scalar `:$x`, a `:$x is raw` the container classification
//! admitted, or an attributive `:$!x` / `:@!a` / `:%!h`) takes the last
//! argument Pair with its key, shaped as the slow binder's named arm shapes
//! it; an unsupplied one takes its constant fill or its type-object default.
//! An attributive parameter then writes the one attribute through `self`'s
//! shared cell, as `bind_param_value` does, before the frame's locals are
//! seeded from the cell.

pub(crate) use super::vm_attr_param_slots::{AttrSlotHint, AttrTarget};
use super::*;
use crate::runtime::AttributiveFill;

/// What a caller of [`Interpreter::bind_named_param_fast`] has to do besides
/// installing the returned value.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub(crate) enum NamedParamBind {
    /// Nothing more.
    Plain,
    /// A `:$x is raw` bound to a plain value: the parameter is a read-only
    /// term once the frame's readonly marks are applied.
    RawReadonly,
    /// An unsupplied parameter whose non-constant default the default
    /// prologue evaluates in the finished frame
    /// (`vm_method_default_prologue`); the returned value is the placeholder.
    DeferredDefault,
}

impl Interpreter {
    /// `value`, which the attributive parameter `name` of a method of `owner`
    /// assigns to its attribute: the elements of a shaped array for an `@`
    /// attribute without a shape (#24001).
    // Cost: O(1) unless `value` is shaped; else as `attributive_param_value_of`.
    fn unshaped_attributive_arg(&mut self, owner: Symbol, name: &str, value: Value) -> Value {
        if !name.starts_with('@') || crate::runtime::utils::shaped_array_shape(&value).is_none() {
            return value;
        }
        self.attributive_param_value_of(owner, name, value.clone())
            .unwrap_or(value)
    }

    /// Bind the named parameter `pd` (index `idx` of `method_def`, declared by
    /// `owner_sym`) from `args`. `attrs_cell` is the invocant's attribute
    /// cell, written for an attributive parameter.
    // Cost: O(a), a = arguments (the last-wins key scan), plus up to four
    // attribute-map probes for an attributive parameter (its interned base
    // name is memoized on the def).
    pub(crate) fn bind_named_param_fast(
        &mut self,
        owner_sym: Symbol,
        method_def: &crate::runtime::MethodDef,
        idx: usize,
        pd: &crate::ast::ParamDef,
        args: &[Value],
        attrs: Option<AttrTarget<'_>>,
    ) -> (Value, NamedParamBind) {
        let attrs_cell = attrs.map(|t| t.cell);
        let hint = attrs.and_then(|t| t.hint);
        let mut outcome = NamedParamBind::Plain;
        // The element a `|%h` hands over may be a container (`%h<x> := $v`),
        // which only an `is rw` or `is raw` parameter keeps.
        let bound = crate::vm::vm_call_eligibility::named_arg_value(pd, args).map(|value| {
            if pd.binds_caller_container() {
                value
            } else {
                value.into_deref()
            }
        });
        let attributive = crate::value::attr_twigil_base(&pd.name);
        let bound = bound.map(|value| {
            if attributive.is_some() {
                self.unshaped_attributive_arg(owner_sym, &pd.name, value.deref_container())
            } else if let Some(plan) = method_def.named_fast(idx)
                && !pd.binds_caller_container()
            {
                // What the gate checked (`named_param_fast_eligible`).
                plan.supplied_value(pd, value)
            } else {
                value
            }
        });
        // `is copy`: the parameter's own container (the gate admits no other
        // trait, `named_traits_fast_ok`). Only an `@`/`%` copy owns a fresh
        // aggregate; a `$` copy is a fresh Scalar holding the same Array or
        // Hash, as in rakudo (#22954).
        let bound = match bound {
            Some(value) if attributive.is_none() && pd.traits.iter().any(|t| t == "copy") => {
                let value = crate::runtime::types::unwrap_varref_value(value);
                Some(match pd.name.chars().next() {
                    Some(sigil @ ('@' | '%')) => {
                        value.deitemize_for_sigil_bind().into_param_copy(sigil)
                    }
                    _ => value.deref_container(),
                })
            }
            bound => bound,
        };
        // An attributive `@`/`%` parameter is the attribute's assignment
        // (`@!a = <arg>`): when the attribute holds a plain container, the
        // contents land in it, as rakudo's `Array.STORE`/`Hash.STORE` do.
        if let Some((_, is_private)) = attributive
            && let Some(cell) = attrs_cell
            && let Some(sigil @ ('@' | '%')) = crate::value::attr_twigil_sigil(&pd.name)
            && (bound.is_some()
                || pd.default.is_none()
                || method_def.attributive_fill(idx).is_some())
            && let Some(stored) = self.bind_attr_aggregate_in_place(
                owner_sym,
                method_def,
                idx,
                (is_private, sigil),
                bound.as_ref(),
                AttrTarget { cell, hint },
            )
        {
            // Also when nothing was given: the assignment makes it exist.
            stored.note_vivified();
            return (stored, outcome);
        }
        let val = match bound {
            // A `:$x is raw` the gate admitted (`method_container_args_light`)
            // and the promotion rewrote: a shared cell or a Proxy aliases the
            // caller's container, anything else is a read-only term.
            Some(v) if pd.binds_caller_container() => {
                let v = crate::runtime::types::unwrap_varref_value(v);
                if !(v.is_container_ref() || v.is_proxy_value()) {
                    outcome = NamedParamBind::RawReadonly;
                }
                v
            }
            // `@`-sigiled (attributive) named param: re-home a List into an
            // Array (mirrors `bind_param_value`); scalar named params are item
            // bindings (mirrors the slow binder's named arm).
            Some(v) if pd.name.starts_with("@!") || pd.name.starts_with("@.") => {
                crate::runtime::types::attributive_array_param_value(v)
            }
            Some(v) if pd.name.starts_with('@') => {
                crate::runtime::types::normalize_positional_param_value(v)
            }
            Some(v) if pd.name.starts_with("%!") || pd.name.starts_with("%.") => {
                crate::runtime::types::attributive_hash_param_value(v)
            }
            Some(v) if pd.name.starts_with('%') => v,
            Some(v) => self.itemize_plain_scalar_param(pd, v),
            // An unsupplied optional named param binds its type-object
            // default. For an attributive param this overwrites the attribute
            // -- the slow path and rakudo both do (pinned by
            // t/tweak-named-fast-path.t).
            None => match method_def
                .named_fast(idx)
                .and_then(|plan| plan.fill.clone())
            {
                Some(default) => default,
                None if let Some(fill) = method_def.attributive_fill(idx) => match fill {
                    AttributiveFill::Scalar(value) => value.clone(),
                    AttributiveFill::EmptyContainer => {
                        crate::runtime::types::missing_optional_param_value(pd)
                    }
                },
                None if let Some(default) = self.omitted_type_default(method_def, idx) => default,
                None if pd.default.is_some() && method_def.default_prologue(idx) => {
                    outcome = NamedParamBind::DeferredDefault;
                    crate::runtime::types::missing_optional_param_value(pd)
                }
                None => {
                    // An omitted `:$x is raw` has no container to store into.
                    if pd.binds_caller_container() {
                        outcome = NamedParamBind::RawReadonly;
                    }
                    self.method_user_named_omitted(method_def, owner_sym, idx)
                        .unwrap_or_else(|| crate::runtime::types::missing_optional_param_value(pd))
                }
            },
        };
        // `:@!t` assigns into the attribute's typed container: the value keeps
        // the declared element type (`has Str:D @.t`, #21844).
        let val = match crate::value::attr_twigil_base(&pd.name) {
            Some((bare, _))
                if attributive.is_some()
                    && (pd.name.starts_with('@') || pd.name.starts_with('%')) =>
            {
                let sigil = if pd.name.starts_with('@') { '@' } else { '%' };
                self.tag_with_declared_attr_type(owner_sym.as_str(), bare, sigil, val)
            }
            _ => val,
        };
        // `:$!x` binds by assignment: an explicit Nil stores the attribute's
        // container default (`BUILD(:$!x)` with `.new(:x(Nil))` leaves `$!x`
        // as `Any`).
        let val = if val.is_nil() && pd.name.starts_with('!') {
            self.attr_store_nil_default(owner_sym.as_str(), &pd.name[1..], '$', val)
        } else {
            val
        };
        // Attributive param: write the one attribute through `self`'s shared
        // cell (the single-key cell write `bind_param_value` performs) BEFORE
        // the frame's locals are read off the cell.
        if let Some((_, is_private)) = attributive
            && let Some(cell) = attrs_cell
        {
            // Inside a BUILD phase this bind counts as "BUILD set it", even
            // unpassed (the type-object bind must suppress the `has $.a = 5`
            // initializer; the seed comparison alone cannot tell -- an untyped
            // attribute's seed IS the same type object). The slow path records
            // this via its exit attr-local sync through
            // `write_attr_cell_by_key`; the fast binders record it here. No-op
            // outside BUILD.
            // A scalar and a container attribute may share a bare name
            // (`has %!c; has $!c`); resolve the storage key by sigil so `:$!c`
            // does not overwrite the `%!c` slot.
            let sigil = crate::value::attr_twigil_sigil(&pd.name).unwrap_or('$');
            let (attr_sym, _) = crate::vm::vm_attr_param_slots::attributive_param_key(
                owner_sym,
                method_def,
                idx,
                (is_private, sigil),
                &cell.as_map(),
                hint,
            );
            self.types.record_build_attr_write(cell, attr_sym);
            // A CStruct object owns its native body before BUILD runs, so the
            // field lands in C memory too (ADR-11209, #20178).
            self.cstruct_store_through(cell, attr_sym, &val);
            val.note_vivified();
            cell.insert(attr_sym, val.clone());
        }
        (val, outcome)
    }
}
