//! The per-item bind of a `for` loop whose one named parameter lives only in
//! its own slot (`ForLoopSpec::param_slot_only`, #19625).
//!
//! The general driver (`exec_for_loop_body_from`) decides a dozen things per
//! item: copies, coercions, `is rw` rejections, element promotion, the
//! writebacks, the readonly marks, multi-parameter severing. For a plain
//! `-> $p` that the body reads only through its slot, every one of those
//! decisions is fixed before the loop starts, and what is left per item is
//! the bind itself. This module is that bind, in the same order the general
//! path performs it, so the two cannot disagree about a loop they both
//! accept.

use super::*;
use crate::opcode::ForLoopSpec;

/// What a slot-only parameter's per-item bind needs, settled once per loop
/// (`SlotOnlyBind::for_loop`).
pub(super) struct SlotOnlyBind<'a> {
    name: &'a str,
    slot: usize,
    /// The source array's name, which a promoted element cell learns.
    container_binding: Option<&'a str>,
    /// The source is immutable: the enclosing topic stays readonly.
    topic_readonly: bool,
    /// The loop's `%`-parameter names (`quanthash_bind_params`).
    quanthash_params: &'a [String],
}

impl<'a> SlotOnlyBind<'a> {
    /// The bind for `spec` when its per-item work is only the slot store: one
    /// named, slot-only, readonly, untyped scalar parameter of a
    /// one-item-per-iteration loop, with no element promotion and no
    /// writeback. `promotes` is whether the loop promotes elements to their
    /// own containers (`ForElementAlias::is_active`), `writes_back` whether
    /// any writeback is on.
    // Cost: O(1).
    pub(super) fn for_loop(
        spec: &ForLoopSpec,
        param_name: Option<&'a str>,
        promotes: bool,
        writes_back: bool,
        container_binding: Option<&'a str>,
        topic_readonly: bool,
        quanthash_params: &'a [String],
    ) -> Option<Self> {
        let name = param_name?;
        let slot = spec.param_local?;
        let plain = spec.param_slot_only
            && !promotes
            && !writes_back
            && !(spec.collect
                || spec.threaded
                || spec.is_rw
                || spec.do_writeback
                || spec.kv_mode
                || spec.arity > 1
                || spec.chunk_local.is_some()
                || spec.param_type_constraint.is_some()
                || !spec.multi_param_names.is_empty()
                || spec.param_sigilless
                || spec.param_raw
                || spec.loop_var_wraps_element)
            && !name.starts_with(['@', '%', '&', '\\']);
        plain.then_some(SlotOnlyBind {
            name,
            slot: slot as usize,
            container_binding,
            topic_readonly,
            quanthash_params,
        })
    }
}

impl Interpreter {
    /// Bind one item to a slot-only parameter (`SlotOnlyBind::for_loop`) and
    /// return the bound value, which a `redo` binds again. The steps are the
    /// general driver's for this shape: a `Proxy` item is fetched (a readonly
    /// parameter binds its value), a promoted element cell learns its source
    /// array's name, the item is itemized into the slot, an immutable source
    /// keeps the enclosing topic readonly, and the QuantHash bind list is the
    /// loop's.
    // Cost: O(1) plus a Proxy item's FETCH.
    #[inline]
    pub(super) fn bind_slot_only_param(
        &mut self,
        bind: &SlotOnlyBind<'_>,
        item: Value,
    ) -> Result<Value, RuntimeError> {
        let item = self.fetched_copy(item)?;
        if let Some(source) = bind.container_binding
            && crate::vm::vm_for_loop_body::binding_carries_element_cell(&item)
            && let ValueView::ContainerRef(cell) = item.view()
        {
            crate::value::retag_element_owner(&cell, source);
        }
        self.topic_state.topic_source_var = None;
        let item = Self::itemize_loop_param(bind.name, item);
        self.locals[bind.slot] = item.clone();
        if bind.topic_readonly && !matches!(item.view(), ValueView::Proxy { .. }) {
            self.lexicals
                .mark_readonly_with("_", crate::ast::ReadonlyKind::Immutable);
        }
        set_quanthash_bind_params(&mut self.topic_state, bind.quanthash_params);
        Ok(item)
    }

    /// Whether `tc` is a coercion type that converts `item`: a parameter then
    /// binds a new value, not the container the item is in.
    // Cost: O(1) for a type that coerces nothing; else one type match.
    pub(super) fn coercion_converts(&mut self, tc: &str, item: &Value) -> bool {
        crate::runtime::types::parse_coercion_type(tc)
            .is_some_and(|(target, _)| !self.type_matches_value(target, &item.deref_container()))
    }

    /// The value a loop parameter `name` declared with the type `tc` binds for
    /// `item`: a coercion type (`-> Int() $o`) coerces the item as a signature
    /// parameter does, any other type refuses an item it does not match.
    // Cost: O(1) for a nominal type; a subset or a coercion runs its code.
    pub(super) fn bind_typed_loop_item(
        &mut self,
        name: &str,
        tc: &str,
        item: Value,
    ) -> Result<Value, RuntimeError> {
        use crate::runtime::types::CoercionBindError;
        let display = super::vm_for_loop_body::for_param_display_name(name);
        if let Some((target, source)) = crate::runtime::types::parse_coercion_type(tc) {
            return self
                .bind_coercion_param_value(&display, tc, target, source, item)
                .map_err(|e| match e {
                    CoercionBindError::TypeCheck(e)
                    | CoercionBindError::Coerce(e)
                    | CoercionBindError::Impossible(e) => e,
                });
        }
        let item = self.types.native_value_in_object(tc, &item).unwrap_or(item);
        if self.type_matches_value(tc, &item) {
            return Ok(item);
        }
        let base = crate::runtime::types::strip_type_smiley(tc).0;
        if self.subset_where_refuses(base, &item) {
            let pd = crate::ast::ParamDef::blank(name.trim_start_matches('$').to_string());
            return Err(self.subset_constraint_binding_error(&pd, &display, tc, base, &item));
        }
        Err(self.typecheck_binding_parameter_failure(&display, tc, &item))
    }

    /// `chunk`, the items one iteration binds to parameters of the types
    /// `constraints`, with the native value that an object boxes in each place
    /// of a native type. `None` when there is none.
    // Cost: O(p), p = parameters, plus that of
    // `TypeState::native_value_in_object` per object; O(p) more to copy.
    pub(super) fn loop_chunk_unboxed(
        &mut self,
        constraints: &[Option<String>],
        chunk: &Value,
    ) -> Option<Value> {
        let ValueView::Array(data, kind) = chunk.view() else {
            return None;
        };
        let mut changed: Option<Vec<Value>> = None;
        for (i, tc) in constraints.iter().enumerate() {
            let (Some(tc), Some(item)) = (tc, data.items().get(i)) else {
                continue;
            };
            if let Some(held) = self
                .types
                .native_value_in_object(tc, &item.deref_container())
            {
                changed.get_or_insert_with(|| data.items().to_vec())[i] = held;
            }
        }
        changed.map(|items| {
            Value::array_with_kind(
                crate::gc::Gc::new(crate::value::ArrayData::new(items)),
                kind,
            )
        })
    }

    /// Refuse the items `chunk` of one iteration when one is not of the type of
    /// its parameter.
    // Cost: O(p) type matches, p = parameters.
    pub(super) fn check_loop_chunk_types(
        &mut self,
        spec: &ForLoopSpec,
        chunk: &Value,
    ) -> Result<(), RuntimeError> {
        if spec.multi_param_type_constraints.is_empty() {
            return Ok(());
        }
        let ValueView::Array(items, ..) = chunk.view() else {
            return Ok(());
        };
        for (i, tc) in spec.multi_param_type_constraints.iter().enumerate() {
            let (Some(tc), Some(item)) = (tc, items.items().get(i)) else {
                continue;
            };
            if !self.type_matches_value(tc, item) {
                let display = spec
                    .multi_param_names
                    .get(i)
                    .map(|name| super::vm_for_loop_body::for_param_display_name(name))
                    .unwrap_or_default();
                return Err(self.typecheck_binding_parameter_failure(&display, tc, item));
            }
        }
        Ok(())
    }

    /// Bind one iteration's item where `sink` puts it: a slot-bound
    /// multi-parameter loop's batch (`LoopItemSink::ChunkSlots`) element by
    /// element into the parameters' slots, anything else through
    /// [`Interpreter::set_loop_topic`]. `names` are the parameters' names and
    /// their slots' hidden names ([`multi_param_syms`]).
    ///
    /// The batch's elements are bound as the bind prefix this replaces bound
    /// them (`for_multi_slot`): a `Proxy` fetched, a container read through,
    /// the value itemized as a `$` store is, and an `@` parameter bound to
    /// the element's list. Each `$` name is marked readonly, as
    /// the prefix marked it, so a write in the body raises as before, and is
    /// mirrored into the env while a run-time name lookup could reach it. A
    /// batch shorter than the parameters raises rakudo's "Too few
    /// positionals" before anything is bound.
    // Cost: O(p), p = parameters, plus a Proxy element's FETCH and, for
    // an `@` parameter, a non-array element's `.list`.
    pub(super) fn set_loop_item(
        &mut self,
        names: &[(Symbol, Symbol)],
        topic_local: Option<usize>,
        sink: super::vm_for_loop_body::LoopItemSink,
        item: Value,
    ) -> Result<(), RuntimeError> {
        if !matches!(
            sink,
            super::vm_for_loop_body::LoopItemSink::ChunkSlots { .. }
        ) {
            self.set_loop_topic(topic_local, sink, item);
            return Ok(());
        }
        let single;
        let elems: &[Value] = match item.view() {
            ValueView::Array(chunk, ..) => {
                single = chunk;
                single.items()
            }
            _ => std::slice::from_ref(&item),
        };
        self.bind_loop_slots(names, sink, elems)
    }

    /// Bind one batch's elements into a slot-bound multi-parameter loop's
    /// slots ([`Interpreter::set_loop_item`]); nothing for any other `sink`.
    // Cost: O(p), p = parameters, plus a Proxy element's FETCH and, for
    // an `@` parameter, a non-array element's `.list`.
    pub(super) fn bind_loop_slots(
        &mut self,
        names: &[(Symbol, Symbol)],
        sink: super::vm_for_loop_body::LoopItemSink,
        elems: &[Value],
    ) -> Result<(), RuntimeError> {
        let super::vm_for_loop_body::LoopItemSink::ChunkSlots { base, count } = sink else {
            return Ok(());
        };
        if elems.len() < count {
            return Err(RuntimeError::new(format!(
                "Too few positionals passed; expected {count} arguments but got {}",
                elems.len()
            )));
        }
        let mirror = crate::opcode::reflective_name_access_possible()
            || crate::opcode::caller_frame_read_possible();
        for (i, elem) in elems.iter().take(count).enumerate() {
            let value = self.fetched_copy(elem.clone())?;
            let slot = base + i;
            let (sym, hidden) = names[i];
            let array = sym.with_str(|name| name.starts_with('@'));
            let value = if array {
                self.deitemize_for_bind(value)?
            } else {
                Self::itemize_scalar_store_value(value.deref_container())
            };
            if mirror {
                self.env_mut().insert_sym(sym, value.clone());
            }
            self.locals[slot] = value;
            // An `@` parameter is an array of its own, never a readonly name.
            if array {
                continue;
            }
            // A statement-form write checks the name, an expression-form one
            // (`do for ... { $a = 9 }`) the slot's own name.
            self.lexicals
                .mark_readonly_sym_with(sym, crate::ast::ReadonlyKind::Alias);
            self.lexicals
                .mark_readonly_sym_with(hidden, crate::ast::ReadonlyKind::Alias);
        }
        Ok(())
    }
}

/// Whether `item`, an item of a list no variable holds, is a value without a
/// container: neither a container, nor the token of a missing element, nor a
/// `Proxy`, which stores by itself.
// Cost: O(1).
pub(super) fn is_bare_item(item: &Value) -> bool {
    !item.is_container_ref()
        && !item.is_varref()
        && !item.is_hash_entry_ref_value()
        && !item.is_proxy_value()
}

impl Interpreter {
    /// Bind-time access of the parameter `param` to `item`, pulled from a lazy
    /// list: an `is rw` one refuses an item without a container, and a `\v` or
    /// `is raw` one becomes read-only for it. The names of several parameters
    /// are checked against their slots of the chunk `item`.
    // Cost: O(p), p = parameters.
    pub(super) fn check_lazy_loop_item(
        &mut self,
        spec: &ForLoopSpec,
        param: Option<Symbol>,
        item: &Value,
    ) -> Result<(), RuntimeError> {
        use super::vm_for_loop_body::for_param_display_name;
        if !spec.do_writeback {
            return Ok(());
        }
        let refusal = |name: &str, item: &Value| {
            crate::runtime::utils::parameter_rw_not_container(&for_param_display_name(name), item)
        };
        if let Some(sym) = param {
            let name = sym.as_str();
            if name.starts_with(['@', '%', '&']) {
                return Ok(());
            }
            if !is_bare_item(item) {
                self.lexicals.unmark_readonly_sym(sym);
            } else if spec.param_sigilless {
                self.lexicals
                    .mark_readonly_sym_with(sym, crate::ast::ReadonlyKind::ImmutableValue);
            } else if spec.param_raw {
                self.lexicals
                    .mark_readonly_sym_with(sym, crate::ast::ReadonlyKind::Immutable);
            } else {
                return Err(refusal(name, item));
            }
            return Ok(());
        }
        // A chunk too short fails the call before any parameter binds.
        if let ValueView::Array(chunk, ..) = item.view()
            && chunk.items().len() >= spec.arity as usize
        {
            for ((name, rw), slot) in spec
                .multi_param_names
                .iter()
                .zip(&spec.multi_param_declared_rw)
                .zip(chunk.items())
            {
                if *rw && !name.starts_with(['@', '%', '&']) && is_bare_item(slot) {
                    return Err(refusal(name, slot));
                }
            }
        }
        Ok(())
    }
}

/// Set the `%`-parameter names a bind preserves a QuantHash for, without
/// reallocating when both the old and the new list are empty (the common
/// case, every iteration of a loop with no `%` parameter).
// Cost: O(k), k = `%` parameters (0 in the common case).
#[inline(always)]
pub(super) fn set_quanthash_bind_params(
    state: &mut crate::runtime::topic_state::TopicState,
    quanthash_params: &[String],
) {
    if !(quanthash_params.is_empty() && state.quanthash_bind_params.is_empty()) {
        state.quanthash_bind_params = quanthash_params.to_vec();
    }
}

/// The names of a slot-bound multi-parameter loop's parameters, each paired
/// with its slot's hidden name, interned once per loop for
/// [`Interpreter::set_loop_item`]; empty for any other loop.
// Cost: O(p), p = parameters.
pub(super) fn multi_param_syms(spec: &ForLoopSpec, code: &CompiledCode) -> Vec<(Symbol, Symbol)> {
    let Some(base) = spec.multi_param_slot_base else {
        return Vec::new();
    };
    spec.multi_param_names
        .iter()
        .enumerate()
        .map(|(i, name)| (Symbol::intern(name), code.locals_sym[base as usize + i]))
        .collect()
}
