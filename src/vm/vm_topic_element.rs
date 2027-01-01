//! The topic of a `.map` block over an Array as the element's own container.
//!
//! The loop binds each element to `$_` by value: a block that only reads its
//! topic costs the array nothing. The first thing in the body that keeps the
//! topic's container (`a => $_`, `\($_)`, `my $x := $_`, a closure, a raw
//! parameter) turns that one element into a container (#23935).

use super::*;

impl Interpreter {
    /// Forget the element a `with` condition read
    /// ([`OpCode::ClearElementSource`]).
    // Cost: O(1).
    pub(super) fn clear_element_source(&mut self) {
        self.topic_state.element_topic_cell = None;
        self.topic_state.element_source = None;
    }

    /// Whether `$_` in `code` is an array element a `.map` bound by value.
    // Cost: O(1).
    #[inline]
    pub(super) fn topic_is_bound_element(&self, code: &CompiledCode) -> bool {
        self.topic_state
            .topic_element
            .as_ref()
            .is_some_and(|element| element.code == std::ptr::from_ref(code) as usize)
    }

    /// Whether the array of the element a `.map` bound to `$_` by value has an
    /// element type or a default, which the element's container answers to.
    // Cost: O(1).
    pub(super) fn topic_element_is_constrained(&self) -> bool {
        self.topic_state
            .topic_element
            .as_ref()
            .is_some_and(|element| {
                self.types.has_container_type_metadata(&element.array)
                    || self.container_default(&element.array).is_some()
            })
    }

    /// The container of the element `$_` was bound to by value in `code`, the
    /// running body, which from here on is its topic; `current` is what `$_`
    /// reads now. Only a block that captures its topic asks, so the elements
    /// of an array that is merely read stay plain values.
    // Cost: O(1).
    pub(super) fn capture_topic_element(
        &mut self,
        code: &CompiledCode,
        current: &Value,
    ) -> Option<Value> {
        if !self.topic_is_bound_element(code) {
            return None;
        }
        let cell = self.promote_topic_element(self.shared_topic(current))?;
        self.set_env_with_main_alias("_", cell.clone());
        Some(cell)
    }

    /// The container the element `(array, index)` became while it was the
    /// topic by value. A body that then bound `$_` to something else has left
    /// it in the array all the same.
    // Cost: O(1).
    pub(crate) fn captured_topic_cell(&self, element: Option<(&Value, usize)>) -> Option<Value> {
        let (array, index) = element?;
        if self.topic_state.topic_element.is_some() {
            return None;
        }
        let _guard = crate::value::container_lock::ContainerStructGuard::acquire_for(None, array);
        let ValueView::Array(items, _) = array.view() else {
            return None;
        };
        items
            .get(index)
            .filter(|held| held.is_container_ref())
            .cloned()
    }

    /// Record that `$_` of the `.map` or `.grep` body `code` is `element` by
    /// value, for the call to come.
    // Cost: O(1).
    pub(crate) fn seat_topic_element(
        &mut self,
        element: Option<(&Value, usize)>,
        code: &CompiledCode,
    ) {
        if self.topic_state.element_rebound {
            // The last call's `$_ := $x` is over.
            self.env_mut().remove_sym(
                crate::runtime::runtime_var_meta::sigilless_alias_key_for_sym(
                    crate::symbol::wk::topic(),
                ),
            );
        }
        self.topic_state.set_topic_element(element, code);
    }

    /// [`Self::capture_topic_element`] once the running body is known to have
    /// such a topic: its container, or `current` when the array lost the
    /// element.
    // Cost: O(1).
    pub(super) fn capture_running_topic_element(&mut self, current: Value) -> Value {
        let Some(cell) = self.promote_topic_element(self.shared_topic(&current)) else {
            return current;
        };
        self.set_env_with_main_alias("_", cell.clone());
        cell
    }

    /// [`Self::capture_topic_element`] for a closure `code` creates that names
    /// the topic without having one of its own (a pointy block, a routine).
    // Cost: O(p + f), p = parameters, f = free names of the closure, in a
    // `.map` block over an Array; O(1) elsewhere.
    pub(super) fn capture_topic_element_in_closure(
        &mut self,
        code: &CompiledCode,
        cc_idx: Option<u32>,
        param_defs: &[crate::ast::ParamDef],
    ) {
        let topic = crate::symbol::wk::topic();
        if self.topic_is_bound_element(code)
            && param_defs.iter().all(|pd| pd.name != "_")
            && cc_idx.is_some_and(|cc| {
                code.closure_compiled_codes[cc as usize]
                    .free_var_syms
                    .contains(&topic)
            })
            && let Some(current) = self.get_env_with_main_alias("_")
        {
            self.capture_topic_element(code, &current);
        }
    }

    /// [`Self::capture_topic_element`] for a `$_` argument of the call that
    /// pushed the running frame.
    // Cost: O(1).
    pub(crate) fn capture_caller_topic_element(&mut self) -> Option<Value> {
        let caller = self.call_frames.last()?.caller_code;
        if self.topic_state.topic_element.as_ref()?.code != caller {
            return None;
        }
        let topic = crate::symbol::wk::topic();
        let current = self.call_frames.last()?.saved_env.get_sym(topic)?.clone();
        let cell = self.promote_topic_element(current)?;
        self.call_frames
            .last_mut()?
            .saved_env
            .insert_sym(topic, cell.clone());
        Some(cell)
    }

    /// The container a `$_` argument of the call that pushed the running
    /// frame was read from, when the caller's topic is no slot of its frame.
    /// One that the caller assigned to holds a plain value: it gets a
    /// container, which the caller and what keeps the parameter share, as
    /// `bind_light_sigilless_args` gives it one.
    /// `slot` is the topic's slot by the call site's map, for an argument
    /// that carries none (a method's, a code object's).
    // Cost: O(d) env probe, d = scope depth, plus O(l) over the caller's
    // locals when the call site does not tell the topic's slot.
    pub(crate) fn caller_env_topic_cell(
        &mut self,
        arg: &Value,
        slot: Option<u32>,
    ) -> Option<Value> {
        if arg
            .varref_slot()
            .or(slot)
            .is_some_and(|slot| slot != u32::MAX)
            || self.name_is_readonly_binding_for("_", Some(crate::symbol::wk::topic()))
        {
            return None;
        }
        let topic = crate::symbol::wk::topic();
        let frame = self.call_frames.last_mut()?;
        // Without a word on the slot, the env of a caller that keeps a topic in
        // one has a copy of it.
        if arg.varref_slot().or(slot).is_none() {
            if frame.caller_code == 0 {
                return None;
            }
            // SAFETY: `caller_code` is the address of the `CompiledCode` the
            // caller was running when it pushed this frame; that caller is
            // suspended until the frame pops, so its code is alive while the
            // frame is on `call_frames` (as in `caller_topic_slot_cell`).
            let caller = unsafe { &*(frame.caller_code as *const CompiledCode) };
            if caller.locals_sym.iter().any(|sym| {
                *sym == topic
                    || *sym == crate::symbol::wk::loop_topic()
                    || crate::symbol::wk::is_topic_slot_sym(*sym)
            }) {
                return None;
            }
        }
        let held = frame.saved_env.get_sym(topic)?;
        if !held
            .deref_container()
            .same_binding(&crate::runtime::types::unwrap_varref_value(arg.clone()))
        {
            return None;
        }
        if held.is_container_ref() {
            return Some(held.clone());
        }
        if held.is_proxy_value()
            || held.is_varref()
            || matches!(held.view(), ValueView::HashEntryRef { .. })
            || crate::vm::vm_call_light_sigilless::is_untyped_aggregate(held)
            || crate::vm::vm_call_light_sigilless::is_typed_aggregate(held)
        {
            return None;
        }
        let cell = held.clone().into_container_ref();
        frame.saved_env.insert_sym(topic, cell.clone());
        Some(cell)
    }

    /// `current`, what `$_` reads, or the cell that the running body shares its
    /// `$_` through with a block it made.
    // Cost: O(1).
    fn shared_topic(&self, current: &Value) -> Value {
        self.env()
            .get_sym(crate::symbol::wk::topic())
            .filter(|held| held.is_container_ref())
            .unwrap_or(current)
            .clone()
    }

    /// Turn the element behind the topic into a container holding `current`,
    /// what the block has assigned to `$_` so far.
    // Cost: O(1).
    pub(super) fn promote_topic_element(&mut self, current: Value) -> Option<Value> {
        // A block the body made shares `$_` with it through a cell
        // (`share_topic_with_closure`): that one becomes the element's.
        let shared = match current.view() {
            ValueView::ContainerRef(cell) => Some(cell.clone()),
            _ => None,
        };
        let current = current.deref_container();
        let element = self.topic_state.topic_element.take()?;
        if element.index >= Self::promotable_array_len(&element.array)? {
            return None;
        }
        let cell = element.array.array_slot_cell(element.index, true, shared)?;
        let ValueView::ContainerRef(slot) = cell.view() else {
            return None;
        };
        slot.store(current);
        Some(cell)
    }
}
