//! The lean element store for a declared `@` or `%` local (#19285), or for a
//! scalar local that holds an array or a hash (#24613).
//!
//! `@a[$i] = $v` / `%h{$k} = $v` compile to `IndexAssignLocal { slot, .. }`
//! when the running code declares the variable (ADR-14632 §2.5), and the store
//! body already treats that slot as the authoritative place of the container
//! (§2.1, §2.4: a writer that replaces the container by name and not in the
//! slot is a bug). But the body is reached through a preamble that answers the
//! plain case only after asking, by name, every question the general store
//! needs: a bind expression, an attribute mirror, a package-body seed, a user
//! `postcircumfix` remap, and the name-keyed probes of the older fast lanes
//! (`unit_lexical_container_cell`, `unit_lexical_slot`,
//! `our_package_container_key`, an env read of the binding, the slot's
//! constraint record). ~2,500 instructions per array store, ~4,000 per hash
//! store.
//!
//! None of them is a property of the store. This lane answers them from where
//! they are settled:
//!
//! - the chunk (the slot is declared here, a plain user `@`/`%` lexical with
//!   no attribute key, not `our` or `state`, and declared untyped -- or left
//!   unrecorded, as a `:=` binding is, with no by-name constraint record) --
//!   or a private aggregate attribute slot the op's prologue has just
//!   refreshed from the instance's cell (ADR-18356 D2,
//!   `try_lean_attr_element_store`);
//! - no user `postcircumfix` that could answer (none in scope, or for an array
//!   none whose first parameter takes a plain array), and no `:=` pair recorded
//!   on the variable; a sigilless alias record on the name only when it names a
//!   variable bound to the same node;
//! - the container's embedded metadata (an ordinary `Array` / `Hash`, no type
//!   meta, default or native backing; an array slot that takes a plain store,
//!   or an index a little past the end of an untyped array,
//!   a hash entry that is absent or a plain value);
//! - the value and index on the stack (a non-negative `Int` index, or a `Str`
//!   or `Int` key; a plain scalar value, an object, or an ordinary Array, List
//!   or Hash).
//!
//! The container is looked at and written under its lane guard
//! (`vm_container_lane`), so the lane serves a program that has run threads.
//!
//! Anything else returns `false` with the stack untouched, and the caller runs
//! the unchanged general store, which stays the authority on semantics.

use super::vm_container_lane::LeanLane;
use super::vm_element_cell::{hash_entry_takes_store, lean_element_cell};
use super::vm_element_type::{ElementType, declares_array_of};
pub(super) use super::vm_lean_store_value::{
    lean_store_value_is_aggregate, lean_store_value_is_object, lean_store_value_is_plain,
    stores_itself,
};
use super::*;
use crate::value::container_lane::LaneGuard;

/// The most holes a lean array store opens past the end.
pub(super) const MAX_LEAN_GAP: usize = 1024;

/// The container node a store addresses: an ordinary `Array` (or itemized
/// `Array`) node, or a `Hash` node.
pub(super) enum LeanStoreNode {
    Array(crate::gc::Gc<crate::value::ArrayData>),
    Hash(crate::gc::Gc<crate::value::HashData>),
}

impl LeanStoreNode {
    // Cost: O(1).
    #[inline]
    pub(super) fn of(value: &Value) -> Option<Self> {
        match value.view() {
            ValueView::Array(
                items,
                crate::value::ArrayKind::Array | crate::value::ArrayKind::ItemArray,
                // A node `does` composed roles onto serves its roles' overrides
                // (`AT-KEY`, `STORE`, `push`), which only the general paths reach
                // (#21224).
            ) if !items.composition.is_composed() => Some(Self::Array(items.clone())),
            ValueView::Hash(hash) if !hash.composition.is_composed() => {
                Some(Self::Hash(hash.clone()))
            }
            _ => None,
        }
    }
}

/// The variable a lean store writes: a local of the running code, or the cell
/// a closure captured (`try_lean_captured_element_store`).
pub(super) enum LeanStorePlace {
    Slot(usize),
    Captured(Value),
    /// A scalar local that holds the container (`$x[0] = 1`). What the
    /// variable says (its type, `is default`, readonly) is about the scalar,
    /// not about the element: the container alone decides.
    Holder(usize),
}

impl LeanStorePlace {
    /// The local's slot; for a captured variable an index no chunk has, whose
    /// declared constraint reads `Unrecorded` ("ask by name").
    // Cost: O(1).
    #[inline(always)]
    pub(super) fn slot(&self) -> usize {
        match self {
            Self::Slot(slot) | Self::Holder(slot) => *slot,
            Self::Captured(_) => usize::MAX,
        }
    }

    /// The element type a store must satisfy: the variable's (`constraint`),
    /// or, for a scalar, that of the container it holds.
    // Cost: O(1); one intern for a scalar's typed container.
    #[inline(always)]
    fn element_constraint(
        &self,
        constraint: Option<Symbol>,
        value_type: Option<&str>,
    ) -> Option<Symbol> {
        match self {
            Self::Holder(_) => value_type.map(Symbol::intern),
            _ => constraint,
        }
    }
}

/// Where the value and index sit on the stack for a store the lane accepted
/// up to the container checks.
struct LeanStoreOperands {
    value_at: usize,
    index_at: usize,
    /// The variable's element constraint, when it has one the lane can
    /// check ([`Interpreter::lean_store_variable_constraint`]); the container
    /// must then carry the same element type (ADR-22584 slice 3).
    constraint: Option<Symbol>,
}

impl Interpreter {
    /// Store the value on the stack into the element of the `@` or `%` local
    /// in `slot` that the index on the stack names, when every condition in the
    /// module docs holds. `true` = stored (the stack holds the store's result,
    /// as the general store leaves it); `false` = declined, stack untouched.
    // Cost: O(1) amortized (an in-place slot write or append, or one hash
    // insert); plus O(k) to copy a new hash key, k = key bytes.
    pub(super) fn try_lean_local_element_store(
        &mut self,
        code: &CompiledCode,
        slot: u32,
        name_idx: u32,
        is_positional: bool,
        index_first: bool,
    ) -> bool {
        let slot = slot as usize;
        if slot >= self.locals.len() {
            return false;
        }
        if code.lean_holder_slot(slot) {
            let place = LeanStorePlace::Holder(slot);
            return if is_positional {
                self.try_lean_array_store(code, &place, name_idx, index_first)
                    || self.try_lean_buffer_store(code, slot, name_idx, index_first)
            } else {
                self.try_lean_hash_store(code, &place, name_idx, index_first)
            };
        }
        if is_positional {
            code.lean_element_store_slot(slot)
                && self.try_lean_array_store(
                    code,
                    &LeanStorePlace::Slot(slot),
                    name_idx,
                    index_first,
                )
        } else {
            code.lean_hash_store_slot(slot)
                && self.try_lean_hash_store(
                    code,
                    &LeanStorePlace::Slot(slot),
                    name_idx,
                    index_first,
                )
        }
    }

    /// The same store into a private aggregate attribute's slot, which the
    /// op's prologue has just refreshed from the instance's cell (ADR-18356
    /// D2): the slot then holds the attribute's own node, and the store
    /// writes into it in place as the general store does. The operands are
    /// in the general store's order (value below index).
    // Cost: as `try_lean_local_element_store`.
    pub(super) fn try_lean_attr_element_store(
        &mut self,
        code: &CompiledCode,
        slot: usize,
        name_idx: u32,
        is_positional: bool,
    ) -> bool {
        if slot >= self.locals.len() || !code.is_private_aggregate_attr_slot(slot) {
            return false;
        }
        if self.attr_container_may_be_shared() {
            return false;
        }
        if is_positional {
            self.try_lean_array_store(code, &LeanStorePlace::Slot(slot), name_idx, false)
        } else {
            self.try_lean_hash_store(code, &LeanStorePlace::Slot(slot), name_idx, false)
        }
    }

    /// The lane of the variable a store addresses.
    // Cost: as `lean_store_slot_lane`.
    #[inline(always)]
    pub(super) fn lean_store_place_lane(&self, place: &LeanStorePlace) -> Option<LeanLane> {
        match place {
            LeanStorePlace::Slot(slot) | LeanStorePlace::Holder(slot) => {
                self.lean_store_slot_lane(*slot)
            }
            LeanStorePlace::Captured(cell) => Self::lean_store_word_lane(cell),
        }
    }

    /// The array lane once the caller admitted the variable.
    // Cost: O(1) amortized.
    #[inline(always)]
    pub(super) fn try_lean_array_store(
        &mut self,
        code: &CompiledCode,
        place: &LeanStorePlace,
        name_idx: u32,
        index_first: bool,
    ) -> bool {
        let Some(ops) = self.lean_store_preamble(code, place, name_idx, true, index_first) else {
            return false;
        };
        let ValueView::Int(i) = self.stack[ops.index_at].view() else {
            return false;
        };
        let Ok(i) = usize::try_from(i) else {
            return false;
        };
        // The checks below and the write run under the container's guard.
        let Some(LeanLane {
            guard,
            node: LeanStoreNode::Array(items),
            cell: slot_cell,
        }) = self.lean_store_place_lane(place)
        else {
            return false;
        };
        let constraint = place.element_constraint(ops.constraint, items.value_type.as_deref());
        // A jagged array's element store makes a row (#19282).
        if !lean_container_type_agrees(
            constraint,
            items.value_type.as_deref(),
            items.key_type.is_some(),
            items.declared_type.as_deref(),
            &self.stack[ops.value_at],
        ) || items.has_native_backing()
            || items.default.is_some()
            || items.shape.is_some()
        {
            return false;
        }
        // A store a little past the end of an untyped array opens a gap of
        // `Any` holes, which `store_element` makes and records; a far one is
        // the general store's, which reports a failed allocation.
        let opens_gap = i > items.len()
            && i - items.len() <= MAX_LEAN_GAP
            && constraint.is_none()
            && !items.is_lazy();
        // An element handed out as a container (`{ @a[0] = $x }()`) is stored
        // through its cell.
        let element_cell = items
            .items()
            .get(i)
            .filter(|_| constraint.is_none())
            .and_then(lean_element_cell);
        if !opens_gap
            && element_cell.is_none()
            && !crate::vm::vm_var_assign_element_fast_shared::element_slot_takes_plain_store(
                &items, i,
            )
        {
            return false;
        }
        let node = crate::gc::Gc::as_ptr(&items) as usize;
        if stores_itself(&self.stack[ops.value_at], node)
            || !self.lean_store_alias_agrees(code.const_sym(name_idx), node, slot_cell.as_ref())
        {
            return false;
        }
        // ---- commit ----
        let val = self.lean_store_take_value(&ops);
        if let Some(cell) = element_cell {
            // The element is a `Scalar` whether or not it was handed out as a
            // cell, so what it holds is itemized here too (#25249).
            let stored = Self::itemize_value_for_element_store(val.clone());
            Value::store_through_cell(&cell, &stored);
            drop(guard);
            self.stack.push(Self::itemize_value(val));
            return true;
        }
        let stored = Self::itemize_value_for_element_store(val.clone());
        // SAFETY: audited aliased in-place container write (see
        // `value::aliased_mut`), the same one `try_fast_array_element_assign`
        // makes. No borrow into this node is live across the write: `items` is
        // a `Gc` handle, the `ValueView` and any cell guard it came from are
        // dropped above, and `guard` excludes every other thread from the
        // node.
        let data: &mut crate::value::ArrayData = unsafe { crate::value::gc_contents_mut(&items) };
        let displaced = data.replace_element(i, stored);
        drop(guard);
        drop(displaced);
        self.stack.push(Self::itemize_value(val));
        true
    }

    /// The hash lane once the caller admitted the variable.
    // Cost: O(1) expected, plus O(k) to copy a new key, k = key bytes.
    pub(super) fn try_lean_hash_store(
        &mut self,
        code: &CompiledCode,
        place: &LeanStorePlace,
        name_idx: u32,
        index_first: bool,
    ) -> bool {
        let Some(ops) = self.lean_store_preamble(code, place, name_idx, false, index_first) else {
            return false;
        };
        // The checks read the key's text where it sits on the stack; the
        // commit then moves the key word out.
        let (target, int_key) = {
            let view = self.stack[ops.index_at].view();
            match &view {
                ValueView::Str(key) => (
                    self.lean_hash_store_target(code, place, name_idx, &ops, key.as_str()),
                    None,
                ),
                ValueView::Int(n) => {
                    let key = super::vm_decimal_key::DecimalKey::of(*n);
                    (
                        self.lean_hash_store_target(code, place, name_idx, &ops, key.as_str()),
                        Some(key),
                    )
                }
                _ => return false,
            }
        };
        let Some((lane, hash, present)) = target else {
            return false;
        };
        // ---- commit ----
        let (val, key_value) = self.lean_store_take_value_and_index(&ops);
        let result = match int_key {
            Some(key) => lean_hash_commit(lane, &hash, present, key.as_str(), None, val),
            None if present => match key_value.view() {
                ValueView::Str(key) => lean_hash_commit(lane, &hash, true, key.as_str(), None, val),
                // The key was a `Str` above; any other word is stored by its
                // text, which replaces the same plain entry.
                _ => lean_hash_commit(
                    lane,
                    &hash,
                    false,
                    "",
                    Some(key_value.into_owned_string()),
                    val,
                ),
            },
            // A new `Str` key: its buffer moves into the map when the key word
            // was its only holder (`"key-$i"` just built by the
            // interpolation), instead of being copied and then freed.
            None => lean_hash_commit(
                lane,
                &hash,
                false,
                "",
                Some(key_value.into_owned_string()),
                val,
            ),
        };
        self.stack.push(result);
        true
    }

    /// The container checks of the hash lane, run with the key's text: the
    /// slot holds an ordinary `Hash` node with no type meta, typed keys,
    /// default, bare or cell storage, the entry at `key` is absent or a plain
    /// value, and no sigilless alias redirects the store. `Some((guard, node,
    /// present))` = accepted, the node held under the guard; `None` = decline.
    // Cost: O(1) expected (one hash probe), plus O(k) to hash the key.
    #[inline(always)]
    fn lean_hash_store_target(
        &self,
        code: &CompiledCode,
        place: &LeanStorePlace,
        name_idx: u32,
        ops: &LeanStoreOperands,
        key: &str,
    ) -> Option<(LaneGuard, crate::gc::Gc<crate::value::HashData>, bool)> {
        let Some(LeanLane {
            guard,
            node: LeanStoreNode::Hash(hash),
            cell: slot_cell,
        }) = self.lean_store_place_lane(place)
        else {
            return None;
        };
        let constraint = place.element_constraint(ops.constraint, hash.value_type.as_deref());
        if !lean_container_type_agrees(
            constraint,
            hash.value_type.as_deref(),
            hash.key_type.is_some(),
            hash.declared_type.as_deref(),
            &self.stack[ops.value_at],
        ) || hash.has_typed_keys()
            || hash.default.is_some()
            || hash.bare_values
            || hash.storage_cells
            || hash.pseudo_stash_6e
        {
            return None;
        }
        // An entry the store replaces by a rule of its own (a typed or
        // readonly cell, a deferred bind token) is the general store's; one
        // some Seq or loop shares is written through its cell by the commit.
        let present = match hash.map.get(key) {
            Some(entry) => {
                if !hash_entry_takes_store(entry)
                    || (constraint.is_some() && entry.is_container_ref())
                {
                    return None;
                }
                true
            }
            None => false,
        };
        let node = crate::gc::Gc::as_ptr(&hash) as usize;
        if stores_itself(&self.stack[ops.value_at], node)
            || !self.lean_store_alias_agrees(code.const_sym(name_idx), node, slot_cell.as_ref())
        {
            return None;
        }
        Some((guard, hash, present))
    }

    /// The conditions both lanes share, settled before the container is
    /// looked at: the process latches, the stack shape and value, and the
    /// variable's `:=` pair, readonly flag, `is default` and constraint.
    /// `None` = decline.
    // Cost: O(1) expected (a few latch loads and symbol-keyed probes).
    #[inline(always)]
    fn lean_store_preamble(
        &self,
        code: &CompiledCode,
        place: &LeanStorePlace,
        name_idx: u32,
        is_positional: bool,
        index_first: bool,
    ) -> Option<LeanStoreOperands> {
        if self.user_subscript_routine_may_answer(is_positional)
            && !(is_positional
                && matches!(place, LeanStorePlace::Slot(slot) | LeanStorePlace::Holder(slot)
                    if self.user_subscripts_reject_slot(*slot)))
        {
            return None;
        }
        let n = self.stack.len();
        if n < 2 {
            return None;
        }
        // `index_first` emits the index below the value; the general store
        // swaps them before it starts.
        let (value_at, index_at) = if index_first {
            (n - 1, n - 2)
        } else {
            (n - 2, n - 1)
        };
        let value = &self.stack[value_at];
        if !(lean_store_value_is_plain(value)
            || lean_store_value_is_object(value)
            || lean_store_value_is_aggregate(value))
        {
            return None;
        }
        let constraint = self.lean_store_place_constraint(code, place, name_idx)?;
        Some(LeanStoreOperands {
            value_at,
            index_at,
            constraint,
        })
    }

    /// [`Self::lean_store_variable_constraint`] for any place: a scalar that
    /// holds the container only declines a name a `:=` pair is recorded on.
    // Cost: as `lean_store_variable_constraint`.
    #[inline(always)]
    pub(super) fn lean_store_place_constraint(
        &self,
        code: &CompiledCode,
        place: &LeanStorePlace,
        name_idx: u32,
    ) -> Option<Option<Symbol>> {
        if !matches!(place, LeanStorePlace::Holder(_)) {
            return self.lean_store_variable_constraint(code, place.slot(), name_idx);
        }
        let paired = !self.local_bind_pairs.is_empty()
            && self.bind_pair_names_container(code, code.const_sym(name_idx).as_str());
        (!paired).then_some(None)
    }

    /// [`Self::lean_store_variable_ok`] for the element-store lanes, which
    /// also take a typed variable (ADR-22584 slice 3): `Some(None)` for an
    /// untyped one, `Some(Some(t))` for one whose by-name element constraint
    /// is `t` (the container is then checked to carry `t` too, and the value
    /// to plainly be a `t`), `None` = decline.
    // Cost: O(1) expected (a few symbol-keyed probes, one intern of the
    // constraint text for a typed variable).
    #[inline(always)]
    pub(super) fn lean_store_variable_constraint(
        &self,
        code: &CompiledCode,
        slot: usize,
        name_idx: u32,
    ) -> Option<Option<Symbol>> {
        if self.lean_store_variable_ok(code, slot, name_idx) {
            return Some(None);
        }
        if !crate::vm::vm_call_light_nominal::type_site_cache_enabled()
            || !matches!(
                code.declared_constraint(slot),
                crate::binding_desc::DeclaredConstraint::Unrecorded
            )
        {
            return None;
        }
        let var_sym = code.const_sym(name_idx);
        if (!self.local_bind_pairs.is_empty()
            && self.bind_pair_names_container(code, var_sym.as_str()))
            || self.lexicals.is_readonly_sym(var_sym)
            || (crate::runtime::runtime_var_default::var_default_possible()
                && self.var_default(var_sym.as_str()).is_some())
        {
            return None;
        }
        let record = self.own_var_type_constraint_value_sym(var_sym)?;
        // A `:=` rebind override records a pair; only a plain declaration's
        // own text is taken.
        let ValueView::Str(tc) = record.view() else {
            return None;
        };
        Some(Some(Symbol::intern(tc.as_str())))
    }

    /// The variable half of [`Self::lean_store_preamble`]: the conditions a
    /// store into the variable named by `name_idx` (in `slot`) needs that are
    /// decided by the variable, not by the stack or the container -- no `:=`
    /// pair recorded on it, not readonly, no `is default`, no constraint. None
    /// of them can change without running code: the loop kernels' element
    /// stores check them once per kernel entry (`vm_kernel_elem`).
    // Cost: O(1) expected (a few symbol-keyed probes).
    #[inline(always)]
    pub(super) fn lean_store_variable_ok(
        &self,
        code: &CompiledCode,
        slot: usize,
        name_idx: u32,
    ) -> bool {
        let var_sym = code.const_sym(name_idx);
        // A `:=` pair recorded on this variable's name: the frame may hold a
        // second slot for it the lane does not check (see
        // `bind_pair_names_container`).
        // (The name is only spelled out when a pair is recorded at all.)
        if !self.local_bind_pairs.is_empty()
            && self.bind_pair_names_container(code, var_sym.as_str())
        {
            return false;
        }
        if self.lexicals.is_readonly_sym(var_sym)
            || (crate::runtime::runtime_var_default::var_default_possible()
                && self.var_default(var_sym.as_str()).is_some())
        {
            return false;
        }
        // The slot's constraint, as `decl_type_constraint` reads it for this
        // store: none for a slot the chunk declares untyped; the by-name
        // record for one it leaves unrecorded (a `my @b := @a` binding).
        match code.declared_constraint(slot) {
            crate::binding_desc::DeclaredConstraint::Untyped => true,
            crate::binding_desc::DeclaredConstraint::Unrecorded => {
                self.own_var_type_constraint_value_sym(var_sym).is_none()
            }
            _ => false,
        }
    }

    /// Pop the index and the value of an accepted store; the value is
    /// returned.
    // Cost: O(1).
    #[inline(always)]
    fn lean_store_take_value(&mut self, ops: &LeanStoreOperands) -> Value {
        let val = self.stack.swap_remove(ops.value_at);
        self.stack.pop();
        val
    }

    /// Pop the index and the value of an accepted store; both are returned,
    /// the value first.
    // Cost: O(1).
    #[inline(always)]
    fn lean_store_take_value_and_index(&mut self, ops: &LeanStoreOperands) -> (Value, Value) {
        let val = self.stack.swap_remove(ops.value_at);
        let index = self.stack.pop().unwrap_or(Value::NIL);
        (val, index)
    }

    /// Whether the name of a scalar holding the buffer in `attributes` reaches
    /// that buffer: no `:=` pair and no alias record says otherwise.
    // Cost: as `lean_store_alias_agrees`.
    pub(super) fn lean_buffer_name_agrees(
        &self,
        code: &CompiledCode,
        name_idx: u32,
        attributes: &crate::gc::Gc<crate::value::InstanceAttrs>,
    ) -> bool {
        let name = code.const_sym(name_idx);
        (self.local_bind_pairs.is_empty() || !self.bind_pair_names_container(code, name.as_str()))
            && self.lean_store_alias_agrees(name, crate::gc::Gc::as_ptr(attributes) as usize, None)
    }

    /// Whether a sigilless alias record on the name (ADR-14632 §2.1,
    /// condition 1) leaves the store where the lane would put it. The general
    /// store redirects an aliased name to the variable the record names and
    /// checks that variable's `is default`, readonly flag and constraint by
    /// name; `my @b := @a` records such an alias. When the named variable's
    /// container is the very node (`node`, its `Gc` address) the slot holds
    /// and it carries none of those, both routes write the same element of the
    /// same node.
    // Cost: O(1) when the latch is clear; else one intern and up to four
    // symbol-keyed probes, O(d), d = env tiers walked.
    pub(super) fn lean_store_alias_agrees(
        &self,
        var_sym: Symbol,
        node: usize,
        slot_cell: Option<&crate::gc::Gc<crate::value::ContainerCell>>,
    ) -> bool {
        if !self.lexicals.sigilless_alias_seen() {
            return true;
        }
        let Some(record) = self
            .env()
            .get_sym(crate::meta_ns::MetaNs::SigillessAlias.key(var_sym))
        else {
            return true;
        };
        let ValueView::Str(target) = record.view() else {
            return false;
        };
        // One intern for the target; every probe below takes the symbol.
        let target_sym = Symbol::intern(target.as_str());
        let holds_node = |value: &Value| match value.view() {
            ValueView::Array(items, _) => crate::gc::Gc::as_ptr(&items) as usize == node,
            ValueView::Hash(hash) => crate::gc::Gc::as_ptr(&hash) as usize == node,
            _ => false,
        };
        let same_node = match self.env().get_sym(target_sym) {
            // The target's binding cell: the same cell the slot holds is the
            // same node by construction; any other cell is read.
            Some(bound) => match bound.view() {
                ValueView::ContainerRef(cell) => {
                    slot_cell.is_some_and(|own| crate::gc::Gc::ptr_eq(own, &cell))
                        // Another cell cannot be read safely under the guard
                        // of this one: the general store asks it.
                        || (!crate::value::container_lock::ContainerStructGuard::held()
                            && holds_node(&cell.load()))
                }
                _ => holds_node(bound),
            },
            None => false,
        };
        same_node
            && !self.lexicals.is_readonly_sym(target_sym)
            && !(crate::runtime::runtime_var_default::var_default_possible()
                && self.var_default(target_sym.as_str()).is_some())
            && self.var_type_constraint_value_sym(target_sym).is_none()
    }
}

/// Write `val` at `key` of the accepted hash node and return the store's
/// result (what the caller pushes). `guard` is the one the node was accepted
/// under; it is released before the displaced value drops. A present entry is
/// replaced in place (`key` names it); an absent one is inserted under `owned` when the caller has the key as an
/// owned `String` already, else under a copy of `key`.
// Cost: O(1) expected, plus O(k) to copy a borrowed new key.
#[inline(always)]
pub(super) fn lean_hash_commit(
    guard: LaneGuard,
    hash: &crate::gc::Gc<crate::value::HashData>,
    present: bool,
    key: &str,
    owned: Option<String>,
    val: Value,
) -> Value {
    // SAFETY: audited aliased in-place container write (see
    // `value::aliased_mut`), the one the general hash store makes for a
    // shared node (`use_inplace`). No borrow into this node is live across
    // the write: `hash` is a `Gc` handle, the `ValueView` and any cell
    // guard it came from are dropped by the caller, and `guard` excludes
    // every other thread from the node.
    let data: &mut crate::value::HashData = unsafe { crate::value::gc_contents_mut(hash) };
    let stored = crate::runtime::Interpreter::itemize_value_for_element_store(val.clone());
    let displaced = match owned {
        Some(owned) if !present => data.map.insert(owned, stored.itemize_for_hash_element()),
        _ => Value::hash_replace_through_str(&mut data.map, key, stored),
    };
    drop(guard);
    drop(displaced);
    crate::runtime::Interpreter::itemize_value(val)
}

/// Whether the container's element type and the variable's constraint let
/// the lane store `value` (ADR-22584 slice 3): an untyped variable needs a
/// container with no type meta; a typed one needs a container whose only
/// type meta is that same element type, and a value that plainly is one --
/// a value the builtin or native type takes unchanged ([`ElementType`]), or
/// an instance of exactly that class. Anything else (a subclass, a role, a subset, a smiley, a
/// coercion) is left to the general store, which stays the authority.
// Cost: O(t), t = the constraint text's length.
#[inline(always)]
fn lean_container_type_agrees(
    constraint: Option<Symbol>,
    value_type: Option<&str>,
    has_key_type: bool,
    declared_type: Option<&str>,
    value: &Value,
) -> bool {
    let Some(constraint) = constraint else {
        return value_type.is_none() && !has_key_type && declared_type.is_none();
    };
    let name = constraint.as_str();
    if has_key_type || value_type != Some(name) || !declares_array_of(declared_type, name) {
        return false;
    }
    match value.view() {
        ValueView::Instance { class_name, .. } => class_name == constraint,
        _ => ElementType::named(name).is_some_and(|element| element.takes(value)),
    }
}
