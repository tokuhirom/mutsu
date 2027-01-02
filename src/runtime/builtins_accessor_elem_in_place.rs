//! `$obj.attr<k> = v` / `$obj.attr[i] = v` stored in place when the accessor
//! handed back the attribute's own container.

use super::*;
use crate::value::ValueView;

impl Interpreter {
    /// Store `value` at `index` of `current`, in place, when `current` is the
    /// very `Hash`/`Array` the instance or role mixin `target` holds in its `method`
    /// attribute. Returns whether it stored.
    ///
    /// The attribute is one container in raku, shared by everything bound to
    /// it (`my $t := $a.u`), so an element write through the accessor lands in
    /// it. Rebuilding the container and rebinding its holders by identity
    /// (the general path in `builtin_index_assign_method_lvalue`) reaches the
    /// env and other instances, but not a `:=` alias in a local slot, which
    /// kept the old container (#10897).
    ///
    /// An rw method named apart from the attribute it exposes is matched by
    /// the container's identity instead of by name.
    ///
    /// Anything else -- an accessor returning a copy, a computed container, an
    /// argumented accessor -- is left to that general path.
    ///
    /// With `bind` (`$obj.h<k> := $x`, a Hash only) `value` is the cell that
    /// becomes the element.
    // Cost: O(1) expected for an accessor named as its attribute; O(a), a =
    // the instance's attributes, when the method is named apart from it.
    pub(super) fn store_accessor_element_in_place(
        &mut self,
        target: &Value,
        method: &str,
        current: &Value,
        index: &Value,
        value: &Value,
        bind: bool,
    ) -> Result<bool, RuntimeError> {
        let instance_cell;
        let mixin_node;
        let map = match target.view() {
            ValueView::Instance { attributes, .. } => {
                instance_cell = attributes.clone();
                instance_cell.as_map()
            }
            // A role mixed into a plain value (`1 but R`) keeps its attributes
            // under owner-qualified keys, so the slot is found by identity.
            ValueView::Mixin(_, mixins) => {
                mixin_node = mixins.clone();
                mixin_node.attributes().as_map()
            }
            _ => return Ok(false),
        };
        let held = {
            match map.get(method) {
                Some(slot) => crate::runtime::builtins_multidim_assign::deref_lvalue_value(slot.clone()),
                // An rw method named apart from its attribute (`method hh()
                // is rw { nqp::getattr(self, P, '%!h') }`) hands back one of
                // the instance's own containers all the same: find it by
                // identity (#17476).
                None => match map
                    .values()
                    .map(|slot| crate::runtime::builtins_multidim_assign::deref_lvalue_value(slot.clone()))
                    .find(|held| crate::value::identity::same_aggregate_node(held, current))
                {
                    Some(held) => held,
                    None => return Ok(false),
                },
            }
        };
        // The store below can run user code, which may write the same cell.
        drop(map);
        // An element is a Scalar and cannot hold `Nil`: it takes the
        // container's own default (ADR-0049), as `decay_nil_container_elements`
        // gives the general path's rebuilt container.
        let value = if value.is_nil() {
            let default = self.typed_container_default(current);
            if default.is_nil() {
                value.clone()
            } else {
                default
            }
        } else {
            value.clone()
        };
        let value = &value;
        match (current.view(), held.view()) {
            (ValueView::Hash(cur), ValueView::Hash(attr)) if crate::gc::Gc::ptr_eq(&cur, &attr) => {
                if cur.key_type.is_some() {
                    let which = crate::runtime::utils::value_which_key(index);
                    current.hash_record_original_key(&which, index);
                    // SAFETY: aliased in-place mutation of a shared container;
                    // see `gc_contents_mut`. No borrow into the map is live.
                    let data = unsafe { crate::value::gc_contents_mut(&cur) };
                    store_hash_element(&mut data.map, which, value.clone(), bind);
                } else {
                    // The same key the general path stores under: a bare type
                    // object coerces to "" with its warning.
                    let key = if Self::key_runs_str(index) {
                        self.plain_hash_key(index)?
                    } else {
                        index.to_string_value()
                    };
                    let data = unsafe { crate::value::gc_contents_mut(&cur) };
                    store_hash_element(&mut data.map, key, value.clone(), bind);
                }
                Ok(true)
            }
            (ValueView::Array(cur, _), ValueView::Array(attr, _))
                if !bind && crate::gc::Gc::ptr_eq(&cur, &attr) =>
            {
                let Ok(idx) = usize::try_from(crate::runtime::to_int(index)) else {
                    return Ok(false);
                };
                if idx >= cur.len() {
                    // A shaped array does not grow; its bounds error is the
                    // general path's.
                    if crate::runtime::utils::is_shaped_array(current) {
                        return Ok(false);
                    }
                    current.array_grow_to(idx);
                }
                Ok(current.array_set_in_place(idx, value.clone()))
            }
            _ => Ok(false),
        }
    }
}

impl Interpreter {
    /// `$obj.attr<k> = v` for the common shape, before the general
    /// `__mutsu_index_assign_method_lvalue` path: an instance's plain
    /// generated accessor of a Str-keyed `%` attribute, a Str key, a plain
    /// item value, no method arguments and no bind. The element type checks
    /// the general path makes (the attribute's declared element type and the
    /// container's own metadata) are made here, and the value is stored into
    /// the attribute's own Hash in place. Every other shape -- and a value
    /// that fails a check, whose error the general path reports -- answers
    /// `None`, leaving `args` untouched for the general path.
    // Cost: O(1) expected: one accessor-plan memo lookup, one constraint memo
    // lookup, at most two type checks and one hash insert.
    pub(crate) fn try_accessor_hash_elem_store_lane(
        &mut self,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        let Some(crate::lvalue_call_values::ValueLvalueCall::IndexAssignMethod(call)) =
            crate::lvalue_call_values::classify_values(crate::lvalue_call::INDEX_ASSIGN_METHOD, args)
        else {
            return None;
        };
        let index = &call.index.unwrap_varref().deref_container();
        if call.method_args.is_some() || !matches!(index.view(), ValueView::Str(_)) {
            return None;
        }
        // The arguments may still be as the call site pushed them: a
        // variable's `VarRef` or its scalar cell.
        let value = &call.value.unwrap_varref().deref_container();
        if !super::builtins_accessor_array_elem::plain_element_value(value) {
            return None;
        }
        let target = &call.invocant.unwrap_varref().deref_container();
        let ValueView::Instance {
            class_name,
            attributes,
            ..
        } = target.view()
        else {
            return None;
        };
        let ValueView::Str(method) = call.method.unwrap_varref().view() else {
            return None;
        };
        let method_sym = crate::symbol::Symbol::intern(&method);
        let elem_tc = self.accessor_elements_constraint(class_name, method_sym)?;
        let _guard = attribute_store_guard(&attributes, &method);
        let current = match self.try_plain_accessor_value(target, method_sym)? {
            Ok(current) => current,
            Err(e) => return Some(Err(e)),
        };
        if current.is_proxy_value() || current.is_immutable_map() {
            return None;
        }
        let ValueView::Hash(hash) = current.view() else {
            return None;
        };
        if hash.key_type.is_some() {
            return None;
        }
        let key = index.to_string_value();
        // A Proxy element mediates its own store, and a read-only key refuses
        // it: the general path's. A bound (`:=`) element's cell takes the
        // value through `hash_insert_through`, as on the general path.
        if let Some(existing) = Self::existing_element_container(&current, index, false)
            && existing.is_proxy_value()
        {
            return None;
        }
        if Self::check_assign_key_writable(&hash, &key).is_err() {
            return None;
        }
        if let Some(tc) = elem_tc.as_deref()
            && !matches!(tc, "Mu" | "Any")
            && !matches!(self.declared_type_accepts(tc, value), Ok(true))
        {
            return None;
        }
        if let Some(info) = self.types.container_type_metadata(&current) {
            let constraint = info.value_type.as_str();
            if !constraint.is_empty()
                && !matches!(constraint, "Mu" | "Any")
                && elem_tc.as_deref() != Some(constraint)
                && (crate::runtime::types::is_coercion_constraint(constraint)
                    || !self.declared_type_matches(constraint, value))
            {
                return None;
            }
        }
        match self.store_accessor_element_in_place(target, &method, &current, index, value, false) {
            Ok(true) => Some(Ok(value.clone())),
            Ok(false) => None,
            Err(e) => Some(Err(e)),
        }
    }

    /// The element type constraint of `class`'s public `%` or `@` attribute
    /// behind the accessor `method`: `Some(None)` when the elements are
    /// untyped (or the attribute is a `$` one, whose type constrains the
    /// attribute itself), `Some(Some(t))` for a typed one, `None` when no
    /// plain public attribute answers, it is an object hash or its elements
    /// have a coercion type.
    // Cost: O(1) expected after the first call per (class, accessor) and
    // registry generation; O(m) to resolve, m = the class's MRO.
    pub(super) fn accessor_elements_constraint(
        &mut self,
        class: crate::symbol::Symbol,
        method: crate::symbol::Symbol,
    ) -> Option<Option<String>> {
        let generation = self.types.registry_write_generation();
        let aliases = self.types.package_type_aliases.len();
        if let Some((g, a, answer)) = self.caches.accessor_elem_constraint.get(&(class, method))
            && *g == generation
            && *a == aliases
        {
            return answer.clone();
        }
        let answer = match self.types.find_public_class_attribute(class.as_str(), method.as_str()) {
            Some(attr) if attr.sigil == '%' => {
                match self.get_attr_type_constraint(attr.owner.as_str(), method.as_str()) {
                    None => Some(None),
                    Some(tc) => {
                        let (value_type, key_type) =
                            crate::runtime::types::split_object_hash_constraint(&tc);
                        if key_type.is_some() {
                            None
                        } else {
                            Some(Some(value_type.to_string()))
                        }
                    }
                }
            }
            Some(attr) if attr.sigil == '@' => {
                Some(self.get_attr_type_constraint(attr.owner.as_str(), method.as_str()))
            }
            Some(attr) if attr.sigil == '$' => Some(None),
            _ => None,
        }
        // A coercion type converts what it stores: the general path's.
        .filter(|tc| {
            !tc.as_deref()
                .is_some_and(crate::runtime::types::is_coercion_constraint)
        });
        self.caches
            .accessor_elem_constraint
            .insert((class, method), (generation, aliases, answer.clone()));
        answer
    }
}

/// Keep other threads out of the container that the attribute behind the
/// accessor `method` holds, for an element store through the accessor.
///
/// It is keyed on the invocant's attribute cell, the one address no store
/// moves (ADR-0068 §4 step 3), and on the container's own node: whoever holds
/// the container itself (`$obj.h<k>:delete`, `$obj.a.push`) locks that one. A
/// method named apart from its attribute gives the first key only.
// Cost: O(1) expected; one retry per concurrent re-seat of the attribute.
pub(super) fn attribute_store_guard(
    attributes: &crate::value::InstanceAttrs,
    method: &str,
) -> Option<crate::value::container_lock::ContainerStructGuard> {
    crate::value::container_lock::ContainerStructGuard::acquire_for_cell_holding(
        std::ptr::from_ref(attributes) as usize,
        || {
            let held = attributes.as_map().get(method).cloned();
            held.map_or(Value::NIL, |held| {
                crate::runtime::builtins_multidim_assign::deref_lvalue_value(held)
            })
        },
    )
}

/// Store `value` under `key`: into the element's container, or with `bind` as
/// the element's container.
// Cost: O(1) expected.
fn store_hash_element(map: &mut crate::value::ValueMap, key: String, value: Value, bind: bool) {
    if bind {
        map.insert(key, value);
    } else {
        Value::hash_insert_through(map, key, value);
    }
}
