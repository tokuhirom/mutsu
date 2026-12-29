//! Running the ops of `vm_spec_body_nested`: small lists, and stores into the
//! containers of the routine that declares a nested sub.

use super::vm_spec_body::SOp;
use super::vm_spec_exec::{SpecRun, SpecStack};
use super::vm_spec_run::SpecStores;
use super::*;
use crate::value::container_lane::LaneGuard;

/// A value that is one element of `[...]` or `(...)` as it is: not a list or
/// a Slip to flatten, and nothing the frame reads first. The type objects are
/// the built-in ones a scalar holds.
// Cost: O(1).
pub(super) fn plain_element(v: &Value) -> bool {
    !v.is_nil()
        && (v.is_inert_scalar_store_payload()
            && !matches!(v.view(), ValueView::Slip(_) | ValueView::Uni(..))
            || v.plain_instance_class().is_some())
}

/// An Array or a Hash in its own item container: one element of a list.
// Cost: O(1).
fn itemized_container(v: &Value) -> bool {
    match v.view() {
        ValueView::Array(items, ArrayKind::ItemArray) => !items.is_lazy(),
        ValueView::Hash(_) => v.hash_is_itemized(),
        _ => false,
    }
}

/// The elements `[v]` copies out of a plain Array or List `v` that is not
/// itemized. `None` when one of them is a container or a hole, which the
/// frame reads.
// Cost: O(n), n = elements.
fn spliced_elements(v: &Value) -> Option<Vec<Value>> {
    let ValueView::Array(items, ArrayKind::Array | ArrayKind::List) = v.view() else {
        return None;
    };
    let source = super::vm_list_assign_contents::private_source(&items);
    let plain = !source.is_lazy()
        && source.shape.is_none()
        && !source.composition.is_composed()
        && source
            .iter()
            .all(|e| plain_element(e) || itemized_container(e));
    plain.then(|| source.iter().cloned().collect())
}

impl Interpreter {
    /// `Destructure`: the elements of `list` into the locals `to`. `None`,
    /// with nothing changed, unless `list` is a plain List or Array with a
    /// plain value for each.
    // Cost: O(e), e = the locals.
    // Out of line, as `spec_small_list` is.
    #[inline(never)]
    pub(super) fn spec_destructure(list: &Value, to: &[u8], locals: &mut [Value]) -> Option<()> {
        // An Array may be restructured by another thread (ADR-0068).
        let snapshot = crate::value::container_read::shared_snapshot(list);
        let ValueView::Array(items, kind) = snapshot.as_ref().unwrap_or(list).view() else {
            return None;
        };
        let plain = match kind {
            ArrayKind::List => !items.is_lazy() && !items.composition.is_composed(),
            _ => super::vm_spec_loop_source::plain_array_source(list),
        };
        if !plain || items.len() < to.len() {
            return None;
        }
        let mut values = [const { Value::NIL }; 4];
        for (v, item) in values.iter_mut().zip(items.iter()).take(to.len()) {
            let item = item.deref_container();
            if !plain_element(&item) {
                return None;
            }
            *v = item;
        }
        for (k, v) in to.iter().zip(values) {
            *locals.get_mut(usize::from(*k))? = v;
        }
        Some(())
    }

    /// `ItemOf`: `container` as `Any.item` gives it, unless a user changed
    /// that method.
    // Cost: O(1), the override probes.
    pub(super) fn spec_item_of(&mut self, container: &Value) -> Option<Value> {
        let plain = match container.view() {
            ValueView::Hash(h) => !h.composition.is_composed(),
            ValueView::Array(a, ArrayKind::Array) => !a.composition.is_composed(),
            _ => false,
        };
        if !plain
            || self.types.wrap_chains_may_reach(container)
            || self.native_lever_a_user_override_sym(container, crate::sym!("item"))
        {
            return None;
        }
        Some(Self::itemize_value(container.clone()))
    }

    /// `RealArray`, `CommaList` and `VarCell` on the values on top of `stack`.
    /// `None`, with nothing changed, for a value the frame flattens or reads.
    // Cost: O(n), n = the list's elements.
    // Out of line: its buffers would sit in every level of a recursive call.
    #[inline(never)]
    pub(super) fn spec_small_list(
        &mut self,
        run: &SpecRun<'_>,
        op: SOp,
        stack: &mut SpecStack,
    ) -> Option<()> {
        match op {
            SOp::VarCell { k, tc } => {
                let v = stack.peek(0)?;
                if !plain_element(v) {
                    return None;
                }
                let slot = *run.spec.local_slots.get(usize::from(k))?;
                let name = run.body.locals.get(slot as usize)?;
                let cell = crate::gc::Gc::new(crate::value::ContainerCell::new(v.clone()));
                let constraint = match tc {
                    u32::MAX => None,
                    tc => Some(run.body.constants.get(tc as usize)?.as_str()?.to_string()),
                };
                self.seed_container_cell_constraint(&cell, name, constraint);
                let cell = Value::container_ref(cell);
                crate::value::name_container_cell(&cell, name);
                stack.set_top(cell)
            }
            SOp::RealArray(n) => {
                let n = usize::from(n);
                // `[@x]` lists the elements of `@x`.
                if n == 1
                    && let Some(items) = spliced_elements(stack.peek(0)?)
                {
                    return stack.set_top(Value::real_array(items));
                }
                let items = stack.top(n)?;
                // `[$x]` of one object may list what it iterates.
                if !items
                    .iter()
                    .all(|v| plain_element(v) || itemized_container(v))
                    || n == 1 && items.iter().any(|v| v.as_instance().is_some())
                {
                    return None;
                }
                let items = stack.pop_n(n)?;
                stack.push(Value::real_array(items))
            }
            SOp::CommaList(n) => {
                let n = usize::from(n);
                // (A container is a `VarCell`'s.)
                if !stack
                    .top(n)?
                    .iter()
                    .all(|v| v.is_container_ref() || plain_element(v))
                {
                    return None;
                }
                let items = stack.pop_n(n)?;
                stack.push(Value::comma_list(items))
            }
            _ => None,
        }
    }

    /// `FreePush`: the value on top of `stack` appended to the array below it,
    /// which stays. The conditions are `try_stack_receiver_array_push`'s; an
    /// array with an element type takes an object of that very class too.
    // Cost: O(1) amortized; O(b) for a typed array, b = bytes of the type's
    // name.
    // Out of line: its buffers would sit in every level of a recursive call.
    #[inline(never)]
    pub(super) fn spec_free_push(
        &mut self,
        run: &SpecRun<'_>,
        at: u16,
        stack: &mut SpecStack,
        (stores, effected): (&mut SpecStores, &mut bool),
    ) -> Option<()> {
        let OpCode::CallMethodMut {
            target_name_idx, ..
        } = run.body.ops.get(usize::from(at))?
        else {
            return None;
        };
        let target = run.body.const_sym(*target_name_idx);
        if crate::local_read_names::any() && target.with_str(crate::local_read_names::possible) {
            return None;
        }
        let v = stack.peek(0)?;
        if !(crate::vm::vm_var_assign_element_lean::lean_store_value_is_plain(v)
            || super::vm_data_push_lean::lean_push_value_is_plain_instance(v))
        {
            return None;
        }
        let array = stack.peek(1)?.clone();
        let items = match array.view() {
            ValueView::Array(items, crate::value::ArrayKind::Array) => items.clone(),
            _ => return None,
        };
        let node = crate::gc::Gc::as_ptr(&items) as usize;
        let look = LaneGuard::node(node)?;
        let typed = items.has_type_meta();
        if items.composition.is_composed()
            || items.has_native_backing()
            || items.default.is_some()
            || items.shape.is_some()
            || items.row_view
            || items.bound_slice
        {
            return None;
        }
        // An untyped node of a name that some declaration types may be one
        // whose declaration has not run yet.
        let admitted = if typed {
            matches!(
                (&items.value_type, &items.key_type, &items.declared_type),
                (Some(ty), None, None)
                    if v.plain_instance_class().is_some_and(|class| class.as_str() == ty)
            )
        } else {
            !crate::runtime::runtime_var_meta::env_type_constraint_seen_for(target)
        };
        drop(look);
        if !admitted || self.native_lever_a_user_override_sym(&array, crate::sym!("push")) {
            return None;
        }
        if !*effected && !self.commit_spec_stores(run.body, run.receiver, stores) {
            return None;
        }
        *effected = true;
        // Free, as it was above: this thread took no other guard since.
        let guard = LaneGuard::node(node);
        debug_assert!(guard.is_some(), "the node's guard was available above");
        let v = stack.pop()?;
        // SAFETY: audited aliased in-place container write (see
        // `value::aliased_mut`), the append `try_stack_receiver_array_push`
        // makes. No borrow into this node is live across the write: `items`
        // is a `Gc` handle, the view it came from is dropped, and `guard`
        // excludes every other thread from the node.
        let data: &mut crate::value::ArrayData = unsafe { crate::value::gc_contents_mut(&items) };
        data.push(Self::itemize_value(v));
        Some(())
    }

    /// `FreeHashStore`: `%h{key} = v` (key, value on `stack`) into variable
    /// `i` of the body's free ones, leaving the value.
    // Cost: O(1) expected, plus O(k) to copy a new key, k = key bytes.
    // Out of line: its buffers would sit in every level of a recursive call.
    #[inline(never)]
    pub(super) fn spec_free_hash_store(
        &mut self,
        run: &SpecRun<'_>,
        i: u16,
        stack: &mut SpecStack,
        (stores, effected): (&mut SpecStores, &mut bool),
    ) -> Option<()> {
        let hash = self.spec_free_read(run, i)?;
        let free = run.spec.frees.get(usize::from(i))?;
        if crate::runtime::runtime_var_meta::env_type_constraint_seen_for(free.name(run.body)) {
            return None;
        }
        if !*effected && !self.commit_spec_stores(run.body, run.receiver, stores) {
            return None;
        }
        // The committed stores stay made whatever the store below answers.
        *effected = true;
        // The element's container itemizes an `[...]`.
        if matches!(
            stack.peek(0)?.view(),
            ValueView::Array(_, crate::value::ArrayKind::Array)
        ) {
            let v = Self::itemize_value(stack.peek(0)?.clone());
            stack.set_top(v)?;
        }
        self.spec_hash_store(stack, &hash)
    }
}
