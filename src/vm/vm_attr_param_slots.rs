//! Where an attributive named parameter (`:$!x`, `:@!a`, `:%!h`) writes, and
//! how an attributive `@`/`%` parameter writes there.
//!
//! # The storage key, resolved once per class layout
//!
//! `bind_named_param_fast` writes an attributive parameter's value into the
//! invocant's attribute cell under the storage key [`Interpreter::attr_key_in_map`]
//! picks: up to four probes of the attribute map, after two memo lookups for
//! the qualified and sigil-prefixed candidate keys. A construction phase step
//! (`BUILD`/`TWEAK`) binds the same parameters into an instance of the same
//! class on every construction, so its plan keeps an [`AttrSlotHint`]: each
//! attributive parameter's declared layout slot, recorded the first time the
//! step runs. A later call on an instance of that layout reads the slot's key
//! instead of probing.
//!
//! The slot is recorded only when the layout makes the choice independent of
//! the instance ([`ClassLayout::site_cacheable_slot`], the rule the per-site
//! attribute caches follow): no declared slot ranked above the chosen key can
//! ever win. A call on an instance with undeclared overflow keys resolves by
//! probing, as every per-site cache does.
//!
//! # `@`/`%` binds store into the attribute's container
//!
//! In rakudo an attributive parameter binds by assignment: `submethod
//! TWEAK(:@!a)` is `@!a = <argument>`, which stores into the container the
//! attribute already holds (`Array.STORE`), and an unpassed one stores the
//! empty list. The attribute keeps its container, so it keeps its descriptor
//! (`@!a.VAR.name` is `@!a`) and a holder of that container sees the new
//! contents. When the class layout knows the attribute is untyped
//! ([`AttrStoreKind::PlainArray`] / [`AttrStoreKind::PlainHash`]) and the
//! slot holds a plain container, [`Interpreter::bind_attr_aggregate_in_place`]
//! does that store, with the same in-place routine the `@!a = ...` store uses
//! ([`crate::vm::vm_var_assign_ops::array_inplace_reassign`]). Anything else -- a typed or
//! traited attribute, a non-container argument, an itemized Hash, a Slip --
//! takes the general bind, which replaces the slot's value.
//!
//! [`ClassLayout::site_cacheable_slot`]: crate::value::ClassLayout::site_cacheable_slot
//! [`AttrStoreKind::PlainArray`]: crate::value::AttrStoreKind::PlainArray
//! [`AttrStoreKind::PlainHash`]: crate::value::AttrStoreKind::PlainHash

use super::*;
use crate::runtime::AttributiveFill;
use crate::value::{ArrayKind, AttrStoreKind};

/// The layout slot of each attributive parameter of one phase-step
/// candidate, for instances of one class layout (see the module doc).
#[derive(Debug, Clone)]
pub(crate) struct AttrSlotHint {
    layout_id: u32,
    /// Indexed by parameter; `None` for a parameter that is not attributive
    /// or whose key the layout cannot settle.
    slots: Box<[Option<u32>]>,
}

/// The attribute cell an attributive parameter writes, with the slot hint
/// of the phase step binding it (`None` for a method call).
#[derive(Clone, Copy)]
pub(crate) struct AttrTarget<'a> {
    pub(crate) cell: &'a crate::gc::Gc<crate::value::InstanceAttrs>,
    pub(crate) hint: Option<&'a AttrSlotHint>,
}

impl AttrSlotHint {
    /// The slot recorded for parameter `idx`, when `map` is an instance of
    /// the hint's layout with no undeclared keys.
    // Cost: O(1).
    #[inline]
    fn slot(&self, idx: usize, map: &crate::value::AttrMap) -> Option<usize> {
        let layout = map.layout()?;
        if layout.id() != self.layout_id || map.has_undeclared() {
            return None;
        }
        self.slots.get(idx).copied().flatten().map(|s| s as usize)
    }
}

impl Interpreter {
    /// Bind the attributive `@`/`%` parameter `idx` by storing `bound` (the
    /// argument, decontainerized; `None` when unpassed: the empty list) into
    /// the container its attribute holds, and return that container for the
    /// frame's local. `None`, with nothing written, when the attribute or the
    /// argument needs the general bind (see the module doc).
    // Cost: O(n), n = elements of the argument (the copy into the
    // attribute's container); O(1) for an unpassed parameter whose
    // attribute is already empty.
    pub(crate) fn bind_attr_aggregate_in_place(
        &mut self,
        owner_sym: Symbol,
        method_def: &crate::runtime::MethodDef,
        idx: usize,
        (is_private, sigil): (bool, char),
        bound: Option<&Value>,
        AttrTarget { cell, hint }: AttrTarget<'_>,
    ) -> Option<Value> {
        let (key, old) = {
            let map = cell.as_map();
            let (key, slot) =
                attributive_param_key(owner_sym, method_def, idx, (is_private, sigil), &map, hint);
            let slot = slot?;
            let kind = map.layout()?.store_kind(slot);
            (key, (kind, map.slot(slot)?.clone()))
        };
        let stored = match (sigil, old) {
            ('@', (AttrStoreKind::PlainArray, old)) => {
                let ValueView::Array(old_gc, ArrayKind::Array) = old.view() else {
                    return None;
                };
                if old_gc.value_type.is_some()
                    || old_gc.declared_type.is_some()
                    || old_gc.default.is_some()
                    || old_gc.shape.is_some()
                {
                    return None;
                }
                store_into_attr_array(&old_gc, bound)?
            }
            ('%', (AttrStoreKind::PlainHash, old)) => {
                if old.hash_is_itemized() {
                    return None;
                }
                let ValueView::Hash(old_gc) = old.view() else {
                    return None;
                };
                if old_gc.value_type.is_some()
                    || old_gc.key_type.is_some()
                    || old_gc.declared_type.is_some()
                    || old_gc.default.is_some()
                {
                    return None;
                }
                store_into_attr_hash(&old_gc, bound)?
            }
            _ => return None,
        };
        // Inside a BUILD phase the bind counts as "BUILD set it", as the
        // general bind records (`bind_named_param_fast`).
        self.types.record_build_attr_write(cell, key);
        Some(stored)
    }
}

impl Interpreter {
    /// Whether every named attributive parameter of `def` (declared by
    /// `owner`) gets, from `args` or its default, a value the fast binders may
    /// store as it is: its type fits the attribute and it holds no `Nil` to
    /// replace. The general binder converts or refuses any other
    /// (`Interpreter::attributive_param_value`).
    // Cost: O(p * a + e), p = attributive parameters, a = arguments,
    // e = elements of the `@`/`%` arguments.
    pub(crate) fn attributive_args_fit(
        &mut self,
        owner: Symbol,
        def: &crate::runtime::MethodDef,
        args: &[Value],
        cell: &crate::value::InstanceAttrs,
    ) -> bool {
        for (idx, pd) in def.param_defs.iter().enumerate() {
            if pd.is_invocant || !pd.named {
                continue;
            }
            let Some((bare, is_private)) = crate::value::attr_twigil_base(&pd.name) else {
                continue;
            };
            let sigil = crate::value::attr_twigil_sigil(&pd.name).unwrap_or('$');
            // The fast binders leave out an element default (`is default`).
            if matches!(sigil, '@' | '%')
                && self
                    .class_attribute_default_with_role_fallback(owner.as_str(), bare)
                    .is_some()
            {
                return false;
            }
            // Nor do they know a declared shape (`has @.a[2]`).
            if sigil == '@' && self.attr_declared_shape(owner.as_str(), bare).is_some() {
                return false;
            }
            let supplied = crate::vm::vm_call_eligibility::named_arg_value(pd, args);
            let omitted = supplied.is_none();
            let mut type_default = false;
            let value = match supplied {
                Some(value) => value.deref_container(),
                // An omitted `@`/`%`/`&` parameter resets its attribute.
                None if sigil != '$' => continue,
                None => match def.attributive_fill(idx) {
                    Some(AttributiveFill::Scalar(value)) => value.clone(),
                    _ => match self.omitted_type_default(def, idx) {
                        Some(default) => {
                            type_default = true;
                            default
                        }
                        None => crate::runtime::types::missing_optional_param_value(pd),
                    },
                },
            };
            // The fast binders leave a computed default to the method body,
            // which does not check it.
            let computed = omitted
                && pd.default.is_some()
                && !type_default
                && def.attributive_fill(idx).is_none();
            let kind = {
                let map = cell.as_map();
                let (_, slot) =
                    attributive_param_key(owner, def, idx, (is_private, sigil), &map, None);
                slot.and_then(|slot| Some(map.layout()?.store_kind(slot)))
            };
            let fits = match (sigil, kind) {
                _ if computed && !matches!(kind, Some(AttrStoreKind::Untyped)) => false,
                ('&', _) => true,
                ('@', Some(AttrStoreKind::PlainArray)) => match value.view() {
                    ValueView::Array(items, _) => !items.iter().any(holds_nil),
                    _ => false,
                },
                ('%', Some(AttrStoreKind::PlainHash)) => match value.view() {
                    ValueView::Hash(map) => {
                        map.value_type.is_none()
                            && map.key_type.is_none()
                            && !map.values().any(holds_nil)
                    }
                    _ => false,
                },
                ('@' | '%', _) => false,
                // A `:D` attribute cannot be reset to its type object.
                (_, Some(AttrStoreKind::Definite)) if value.is_nil() => false,
                // The fast binders reset the attribute themselves.
                _ if value.is_nil() => true,
                (_, Some(kind @ (AttrStoreKind::Nominal | AttrStoreKind::Definite))) => self
                    .get_attr_type_constraint(owner.as_str(), bare)
                    .is_some_and(|tc| {
                        // A sized native type wraps what it stores.
                        crate::runtime::methods_object::native_scalar_default(&tc).is_none()
                            && self.types.coercion_of(&tc).is_none()
                            // The binder runs its `where`, once.
                            && !self.types.is_subset_type_name(&tc)
                            && (kind != AttrStoreKind::Definite
                                || crate::runtime::types::value_is_defined(&value))
                            && self.type_matches_value(&tc, &value)
                    }),
                (_, Some(kind)) => kind.accepts(&value),
                (_, None) => false,
            };
            if !fits {
                return false;
            }
        }
        true
    }
}

/// Whether an element's container holds `Nil`.
// Cost: O(1).
fn holds_nil(item: &Value) -> bool {
    item.with_deref(Value::is_nil)
}

/// The [`AttrSlotHint`] for `def`'s attributive parameters, declared by
/// `owner`, on instances of `map`'s layout; `None` when `map` has no
/// layout. Built once per phase step and class.
// Cost: O(p), p = parameters.
pub(crate) fn attr_slot_hint(
    owner: Symbol,
    def: &crate::runtime::MethodDef,
    map: &crate::value::AttrMap,
) -> Option<AttrSlotHint> {
    let layout = map.layout()?;
    let slots = def
        .param_defs
        .iter()
        .enumerate()
        .map(|(idx, pd)| {
            if pd.is_invocant || !pd.named {
                return None;
            }
            let (_, is_private) = crate::value::attr_twigil_base(&pd.name)?;
            let bare = def.param_attr_base(idx)?;
            let sigil = crate::value::attr_twigil_sigil(&pd.name).unwrap_or('$');
            let key = crate::runtime::Interpreter::attr_key_in_map(
                Some(owner),
                bare,
                is_private,
                sigil,
                map,
            )?;
            let slot = layout.site_cacheable_slot(key, bare, is_private)?;
            u32::try_from(slot).ok()
        })
        .collect();
    Some(AttrSlotHint {
        layout_id: layout.id(),
        slots,
    })
}

/// The storage key the attributive parameter `idx` of `method_def`
/// (declared by `owner_sym`; `(is_private, sigil)` from its name) writes
/// in `map`, and its declared slot when it has one. A key absent from the
/// map is the bare name, which the write then creates.
// Cost: O(1): the hint's slot, else at most four attribute-map probes.
pub(crate) fn attributive_param_key(
    owner_sym: Symbol,
    method_def: &crate::runtime::MethodDef,
    idx: usize,
    (is_private, sigil): (bool, char),
    map: &crate::value::AttrMap,
    hint: Option<&AttrSlotHint>,
) -> (Symbol, Option<usize>) {
    if let Some(slot) = hint.and_then(|h| h.slot(idx, map))
        && let Some(layout) = map.layout()
    {
        return (layout.key_at(slot), Some(slot));
    }
    let bare = method_def.param_attr_base(idx).unwrap_or_else(|| {
        let name = &method_def.param_defs[idx].name;
        Symbol::intern(crate::value::attr_twigil_base(name).map_or(name.as_str(), |(b, _)| b))
    });
    let key =
        crate::runtime::Interpreter::attr_key_in_map(Some(owner_sym), bare, is_private, sigil, map)
            .unwrap_or(bare);
    let slot = if map.has_undeclared() {
        None
    } else {
        map.layout().and_then(|layout| layout.slot_of(key))
    };
    (key, slot)
}

/// `@!a = bound` into the plain attribute Array `old_gc`; `None` for an
/// argument the general bind handles.
// Cost: O(n), n = elements of `bound`; O(1) when both sides are empty.
fn store_into_attr_array(
    old_gc: &crate::gc::Gc<crate::value::ArrayData>,
    bound: Option<&Value>,
) -> Option<Value> {
    let Some(bound) = bound else {
        // Unpassed: the attribute's container stores the empty list.
        if old_gc.is_empty() {
            return Some(Value::array_with_kind(old_gc.clone(), ArrayKind::Array));
        }
        let empty = Value::real_array(Vec::new());
        let ValueView::Array(empty_gc, _) = empty.view() else {
            return None;
        };
        return Some(crate::vm::vm_var_assign_ops::array_inplace_reassign(
            old_gc,
            &empty_gc,
            ArrayKind::Array,
        ));
    };
    let bound = crate::runtime::types::normalize_positional_param_value(bound.clone());
    let ValueView::Array(new_gc, ArrayKind::Array | ArrayKind::List) = bound.view() else {
        return None;
    };
    if crate::gc::Gc::ptr_eq(&new_gc, old_gc) {
        return Some(Value::array_with_kind(old_gc.clone(), ArrayKind::Array));
    }
    // An element holding the attribute's own container is a circular
    // store, whose fixups the general path owns.
    if new_gc
        .iter()
        .any(|v| matches!(v.view(), ValueView::Array(g, _) if crate::gc::Gc::ptr_eq(&g, old_gc)))
    {
        return None;
    }
    Some(crate::vm::vm_var_assign_ops::array_inplace_reassign(
        old_gc,
        &new_gc,
        ArrayKind::Array,
    ))
}

/// `%!h = bound` into the plain attribute Hash `old_gc`; `None` for an
/// argument the general bind handles.
// Cost: O(n), n = entries of `bound`; O(1) when both sides are empty.
fn store_into_attr_hash(
    old_gc: &crate::gc::Gc<crate::value::HashData>,
    bound: Option<&Value>,
) -> Option<Value> {
    let Some(bound) = bound else {
        if old_gc.map.is_empty() {
            return Some(Value::hash_with_data(old_gc.clone()));
        }
        let empty = crate::gc::Gc::new(crate::value::HashData::default());
        return Some(crate::vm::vm_var_assign_ops::hash_inplace_reassign(
            old_gc, &empty,
        ));
    };
    if bound.hash_is_itemized() {
        return None;
    }
    // A slurpy hash's bare values, and an element some variable is bound to:
    // the attribute stores the values, in containers of its own.
    if let ValueView::Hash(data) = bound.view()
        && (data.bare_values || data.map.values().any(Value::is_container_ref))
        && let Some(copy) = bound.detached_container_copy()
    {
        return if data.declared_type.as_deref() == Some("Map") {
            store_into_attr_hash(old_gc, Some(&copy))
        } else {
            // Nobody else holds the copy: its entries move (#23466).
            Some(crate::vm::vm_var_assign_ops::hash_inplace_refill(
                old_gc, copy,
            ))
        };
    }
    let ValueView::Hash(new_gc) = bound.view() else {
        return None;
    };
    if crate::gc::Gc::ptr_eq(&new_gc, old_gc) {
        return Some(Value::hash_with_data(old_gc.clone()));
    }
    // A `Map` gives its pairs; the attribute stays a `Hash`.
    if new_gc.declared_type.as_deref() == Some("Map") {
        let pairs = Value::hash_arc(new_gc.map.clone());
        return Some(crate::vm::vm_var_assign_ops::hash_inplace_reassign(
            old_gc, &pairs,
        ));
    }
    Some(crate::vm::vm_var_assign_ops::hash_inplace_reassign(
        old_gc, &new_gc,
    ))
}
