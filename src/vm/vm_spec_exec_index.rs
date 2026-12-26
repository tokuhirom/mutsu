//! Element reads, aggregate parameters and code-attribute calls of compiled
//! bodies (ADR-22739 S3): `@point[0]` of an `@` parameter and
//! `&!integrand($x)`, as the numerical-integration rule's step runs them.

use super::vm_spec_exec::{SpecRun, SpecStack, Step};
use super::vm_spec_run::SpecStores;
use super::*;
use crate::value::container_lane::LaneGuard;
use crate::value::container_lock::{container_node_addr, multi_mutator_threads_live};

impl Interpreter {
    /// `target[index]` when the frame's `Index` would take its plain-array
    /// fast path (`index_fast_path_element`): an `Int` into a plain
    /// `List`/`Array`, or (`!is_positional`) a key the plain Hash holds,
    /// with no user `postcircumfix:<[ ]>`/`<{ }>` that may answer. `None`
    /// otherwise.
    // Cost: O(1).
    pub(super) fn spec_index(
        &self,
        target: &Value,
        index: &Value,
        is_positional: bool,
    ) -> Option<Value> {
        if self.dispatch.skip_postcircumfix_overload {
            return None;
        }
        if !is_positional {
            // `%h{$k}`: the frame's fast read (`index_fast_path_element`),
            // which no user `postcircumfix:<{ }>` may outrank.
            let elem = super::vm_var_index_ops::hash_fast_path_element(target, index)?;
            return (!self.user_subscript_routine_may_answer(false)).then_some(elem);
        }
        let elem = Self::plain_positional_element(target, index)?;
        if self.user_subscript_routine_may_answer(true)
            && self.plain_list_skips_user_subscript(target) != Some(true)
        {
            return None;
        }
        Some(elem)
    }

    /// Element `i` of the array in the receiver's attribute behind local slot
    /// `idx`, read where the array is: neither the array nor its handle is
    /// copied (a handle is taken once a second mutator thread exists, which
    /// could replace the array under the read). `None` when
    /// [`Self::spec_attr_read`] and [`Self::spec_index`] must answer: the
    /// attribute site is cold,
    /// the array sits in a container, or a user subscript may take it.
    // Cost: O(1).
    pub(super) fn spec_attr_index(&self, run: &SpecRun<'_>, idx: usize, i: i64) -> Option<Value> {
        if self.dispatch.skip_postcircumfix_overload {
            return None;
        }
        let ValueView::Instance { attributes, .. } = run.receiver.view() else {
            return None;
        };
        let body = run.body;
        let (layout_id, slot) = body.attr_sites.cached(body.attr_site_words(), idx)?;
        let user_subscript = self.user_subscript_routine_may_answer(true);
        if multi_mutator_threads_live() {
            // The array is read under its own stripe, never while the
            // instance's lock is held.
            let held = attributes.peek(|map| {
                (map.layout()?.id() == layout_id && !map.has_undeclared())
                    .then(|| map.slot_vivify(slot).cloned())?
            })?;
            let _guard = LaneGuard::node(container_node_addr(&held)?)?;
            let (items, kind) = held.as_array()?;
            if user_subscript && self.plain_list_skips_user_subscript(&held) != Some(true) {
                return None;
            }
            return items.plain_positional_read(kind, i);
        }
        attributes.peek(|map| {
            if map.layout()?.id() != layout_id || map.has_undeclared() {
                return None;
            }
            let held = map.slot_vivify(slot)?;
            let (items, kind) = held.as_array()?;
            if user_subscript && self.plain_list_skips_user_subscript(held) != Some(true) {
                return None;
            }
            items.plain_positional_read(kind, i)
        })
    }

    /// `target{index}:exists` for a plain Hash (no composed role, no
    /// shape, no key type) and a `Str` (or decimal `Int`) key, with no user
    /// `postcircumfix:<{ }>` that may answer: the key is absent, or present
    /// with an ordinary value (`plain_key_read`). `None` otherwise (a bound
    /// entry cell, a proxy, any other target or key): the frame answers.
    // Cost: O(1) expected (one hash probe).
    pub(super) fn spec_exists_key(&self, target: &Value, index: &Value) -> Option<bool> {
        if self.dispatch.skip_postcircumfix_overload
            || self.user_subscript_routine_may_answer(false)
        {
            return None;
        }
        let ValueView::Hash(map) = target.view() else {
            return None;
        };
        if map.composition.is_composed()
            || map.key_type.is_some()
            || map.has_typed_keys()
            || crate::value::shaped_hash::shaped_hash_dims(target).is_some()
        {
            return None;
        }
        // Another thread may be growing the map under the probe (ADR-0068).
        let _structure = LaneGuard::node(container_node_addr(target)?)?;
        super::vm_decimal_key::with_plain_key_text(index, |key| match map.get(key) {
            None => Some(false),
            // An element in its own container (a typed Hash's store).
            Some(e) if e.is_container_ref() => Some(true),
            Some(_) => map.plain_key_read(key).map(|_| true),
        })
    }

    /// `target{index}` passed to a method's readonly parameter
    /// (`IndexArgRef`, no method binding a positional to its caller's
    /// container): the element's value, also when it sits in its own
    /// container (a typed Hash's element), which the binder reads through.
    /// `None` for anything [`Self::spec_index`] and that case do not cover.
    // Cost: O(1) expected (one hash probe).
    pub(super) fn spec_index_arg_key(&self, target: &Value, index: &Value) -> Option<Value> {
        if let Some(v) = self.spec_index(target, index, false) {
            return Some(v);
        }
        self.spec_index_cell_key(target, index, false)
    }

    /// `target{index}` of an entry that sits in its own container: the value
    /// the container holds, a plain scalar or object, or (`rows`) an itemized
    /// Array, which the frame's read gives as it is. Of an absent key: `Any`,
    /// when nothing gives the hash another default.
    // Cost: O(1) expected (one hash probe).
    // Out of line: its buffers would sit in every level of a recursive call.
    #[inline(never)]
    pub(super) fn spec_index_cell_key(
        &self,
        target: &Value,
        index: &Value,
        rows: bool,
    ) -> Option<Value> {
        if self.dispatch.skip_postcircumfix_overload
            || self.user_subscript_routine_may_answer(false)
        {
            return None;
        }
        let ValueView::Hash(map) = target.view() else {
            return None;
        };
        if map.composition.is_composed()
            || map.key_type.is_some()
            || map.has_typed_keys()
            || crate::value::shaped_hash::shaped_hash_dims(target).is_some()
        {
            return None;
        }
        let found = {
            let _guard = LaneGuard::node(container_node_addr(target)?)?;
            super::vm_decimal_key::with_plain_key_text(index, |key| {
                let Some(e) = map.get(key) else {
                    return Some(None);
                };
                if !e.is_container_ref() {
                    return None;
                }
                let v = e.deref_container();
                (v.is_inert_scalar_store_payload()
                    || v.plain_instance_class().is_some()
                    || (rows && matches!(v.view(), ValueView::Array(_, ArrayKind::ItemArray))))
                .then_some(Some(v))
            })?
        };
        if found.is_some() {
            return found;
        }
        // An absent key of an untyped Hash reads as `Any`
        // (`typed_container_default`); a declared default, an element type, a
        // `Map` and a stash answer otherwise.
        (map.declared_type.is_none()
            && !target.is_immutable_map()
            && self.container_default(target).is_none()
            && self.types.container_type_metadata(target).is_none())
        .then(|| Value::package(crate::symbol::wk::any()))
    }

    /// The value a plain `@x` or `%x` parameter (`light_aggregate_sigil`)
    /// binds for `arg` on the lean frame: the caller's untyped `List`/`Array`
    /// or its Hash itself, de-itemized (`light_aggregate_param_value`).
    /// `None` for any other parameter or argument.
    // Cost: O(p), p = parameters.
    pub(super) fn spec_aggregate_param(
        &self,
        def: &crate::runtime::MethodDef,
        i: u16,
        arg: &Value,
    ) -> Option<Value> {
        let inv = usize::from(def.param_defs.iter().any(|pd| pd.is_invocant));
        let pd = def.param_defs.get(usize::from(i) + inv)?;
        let sigil = crate::opcode::FastParamCheck::light_aggregate_sigil(pd)?;
        if !super::vm_light_aggregate_params::light_aggregate_arg_admitted(sigil, arg) {
            return None;
        }
        let arg = crate::runtime::types::unwrap_varref_value(arg.clone());
        match sigil {
            // A typed array registers its constraint under the parameter's
            // name on the frame, for the frame's by-name element stores:
            // leave it to the frame.
            '@' if arg.as_array()?.0.value_type.is_some() => return None,
            '@' => {}
            // A Hash keeps its element type on its own node; a body reads
            // the parameter (no compiled op stores into it by name).
            '%' if !matches!(arg.view(), ValueView::Hash(_)) => return None,
            '%' => {}
            _ => return None,
        }
        Some(arg.deitemize_for_sigil_bind())
    }

    /// `&!f(args)` at body op `at`: the private code attribute of the
    /// receiver, called as the frame's `CallOnCodeVar` calls a bound code
    /// value (`exec_call_on_value_op`, with the op's argument sources).
    /// `None` before the callee ran.
    // Cost: O(a) plus the callee's body, a = arguments.
    pub(super) fn spec_call_attr_code(
        &mut self,
        run: &SpecRun<'_>,
        (at, arity): (u16, u8),
        stack: &mut SpecStack,
        stores: &mut SpecStores,
        effected: &mut bool,
    ) -> Option<Step> {
        let Some(OpCode::CallOnCodeVar {
            name_idx,
            arg_sources_idx,
            bare_args,
            ..
        }) = run.body.ops.get(usize::from(at))
        else {
            return None;
        };
        let n = usize::from(arity);
        if !self.async_state.task_park.active.is_empty()
            || !self.coherence.pending_rw_writeback_sources.is_empty()
            || !self.coherence.pending_local_updates.is_empty()
            || stack.top(n)?.iter().any(|a| a.is_any_pair_value())
        {
            return None;
        }
        let callable = match Self::spec_attr_code_memo_read(run, at) {
            Some(v) => v,
            None => {
                let attr = crate::vm::vm_value_helpers::const_str(run.body, *name_idx)
                    .strip_prefix('!')?;
                self.spec_attr_code_read(run, at, Symbol::intern(attr))?
            }
        };
        // A parameter bound to the caller's variable (`is rw`, `is raw`,
        // `\x`) writes back into the frame's locals, which a compiled
        // body does not have: leave the call to the frame.
        let inner = crate::value::peel_mixins(&callable).0;
        let ValueView::Sub(sub) = inner.view() else {
            return None;
        };
        if sub.param_defs.iter().any(|pd| {
            !pd.named && (pd.sigilless || pd.traits.iter().any(|t| t == "rw" || t == "raw"))
        }) {
            return None;
        }
        // A small pure closure runs frameless, before any store commits.
        #[cfg(feature = "jit")]
        if let Some(v) = self.try_spec_leaf_closure(&callable, stack.top(n)?) {
            stack.truncate(stack.len - n);
            stack.push(v)?;
            return Some(Step::Next);
        }
        if !*effected && !self.commit_spec_stores(run.body, run.receiver, stores) {
            return None;
        }
        *effected = true;
        let args = stack.pop_n(n)?;
        self.sync_source_line(run.body, usize::from(at));
        self.set_pending_callsite_line(None);
        let base = self.stack.len();
        self.stack.push(callable);
        self.stack.extend(args);
        let empty_fns = CompiledFns::default();
        let fns = run.fns.unwrap_or(&empty_fns);
        let r = self.exec_call_on_value_op(
            run.body,
            u32::from(arity),
            *arg_sources_idx,
            *bare_args,
            fns,
        );
        if let Err(e) = r {
            self.stack.truncate(base);
            return Some(Step::Err(e));
        }
        let v = self.stack.pop().unwrap_or(Value::NIL);
        self.stack.truncate(base);
        stack.push(v)?;
        if !self.coherence.pending_rw_writeback_sources.is_empty()
            || !self.coherence.pending_local_updates.is_empty()
        {
            return Some(Step::Drain);
        }
        Some(Step::Next)
    }

    /// The `&!attr` of `CallAttrCode` site `at` through the body's memo:
    /// the slot the last read found, when the receiver's own cell has that
    /// layout (and no undeclared entries); `None` otherwise.
    // Cost: O(1).
    fn spec_attr_code_memo_read(run: &SpecRun<'_>, at: u16) -> Option<Value> {
        let memo = run
            .spec
            .attr_code_memo
            .load(std::sync::atomic::Ordering::Relaxed);
        if memo == 0 || (memo >> 48) as u16 != at {
            return None;
        }
        let layout_id = (memo >> 16) as u32;
        let slot = usize::from((memo as u16).checked_sub(1)?);
        let ValueView::Instance { attributes, .. } = run.receiver.view() else {
            return None;
        };
        attributes.peek(|map| {
            if map.layout()?.id() != layout_id || map.has_undeclared() {
                return None;
            }
            Some(map.slot_vivify(slot)?.deref_container())
        })
    }

    /// `&!attr` read as the frame reads it (`read_attr_cell_by_key`). When
    /// the attribute lives in the receiver's own cell at a declared slot,
    /// the slot is memoized for the next read at site `at`.
    // Cost: O(m), m = mixin layers of the receiver (one keyed probe each).
    fn spec_attr_code_read(&self, run: &SpecRun<'_>, at: u16, bare: Symbol) -> Option<Value> {
        let own = match run.receiver.view() {
            ValueView::Instance { attributes, .. } => Some(attributes.clone()),
            _ => None,
        };
        let found = self.with_self_attr(run.receiver, None, bare, true, '&', |attrs, map, key| {
            let value = map.get_vivify(key).map(|v| v.deref_container());
            let memo = own
                .as_ref()
                .filter(|own| crate::gc::Gc::ptr_eq(own, attrs) && !map.has_undeclared())
                .and_then(|_| {
                    let layout = map.layout()?;
                    let slot = u16::try_from(layout.slot_of(key)?.checked_add(1)?).ok()?;
                    Some((u64::from(at) << 48) | (u64::from(layout.id()) << 16) | u64::from(slot))
                });
            (value, memo)
        });
        match found {
            Some((value, memo)) => {
                if let Some(memo) = memo {
                    run.spec
                        .attr_code_memo
                        .store(memo, std::sync::atomic::Ordering::Relaxed);
                }
                value
            }
            None => self.read_attr_cell_by_key(Some(run.receiver.clone()), None, bare, true, '&'),
        }
    }

    /// `$o.acc{$k} = v` by the general path's own lane
    /// (`try_accessor_hash_elem_store_lane`): a Str key into a plain public
    /// `%` attribute's Hash through its generated accessor, the value type
    /// checked; with `positional`, `$o.acc[$i] = v` into an `@` attribute's
    /// Array (`try_accessor_array_elem_store_lane`). The body's stores commit
    /// first, as before a call: the
    /// receiver may be `$o`. `None` (the frame's call) for any other shape,
    /// with the five operands left on the stack.
    // Cost: O(1) expected, plus the lane's accessor and type checks.
    pub(super) fn spec_accessor_elem_store(
        &mut self,
        run: &SpecRun<'_>,
        (at, positional): (u16, bool),
        stack: &mut SpecStack,
        stores: &mut SpecStores,
        effected: &mut bool,
    ) -> Option<Step> {
        if self.io.is_thread_clone() || self.dispatch.compiled_bodies_miss_a_wrap() {
            return None;
        }
        if !*effected && !self.commit_spec_stores(run.body, run.receiver, stores) {
            return None;
        }
        *effected = true;
        self.sync_source_line(run.body, usize::from(at));
        let operands = stack.top(5)?;
        let stored = if positional {
            self.try_accessor_array_elem_store_lane(operands)?
        } else {
            self.try_accessor_hash_elem_store_lane(operands)?
        };
        let stored = match stored {
            Ok(v) => v,
            Err(e) => return Some(Step::Err(e)),
        };
        stack.truncate(stack.len - 5);
        stack.push(stored)?;
        Some(Step::Next)
    }
}
