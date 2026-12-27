//! ADR-0024's textual-order edge (mutsu#9911): a named sub called *before*
//! the declaration of a variable it reads.
//!
//! ```raku
//! my $c = "outer";
//! { my $c = "inner"; say f() }   # raku: outer
//! sub f { $c }
//! ```
//!
//! The hoisted `RegisterDecl` of `f` runs at the top of the unit, before
//! `my $c = "outer"` has run, so the declaration slot it resolved `$c` to
//! (`free_var_decl_slots`) still holds Nil and there is nothing to box. The
//! in-sequence registration that boxes the live value runs only after the
//! block, so the call inside the block used to fall back to by-name
//! resolution and read the block's shadowing `my $c`.
//!
//! The hoisted pass now seeds a fresh cell (holding `Any`, or an empty
//! Array/Hash) in the declaration slot and in the unit store, and records it
//! here — for a free variable the compiler found declared in the sub's own
//! scope (`hoist_seed_slots`), whose declaration therefore runs after the
//! hoist on every entry of that scope. The declaration's binding reset
//! ([`Interpreter::reset_hoist_pending_cell`]) and its store
//! ([`Interpreter::adopt_hoist_pending_cell`]) then go THROUGH that cell
//! instead of replacing the slot, so the sub, the declaring frame and the
//! store share one container from the hoist on. A call that runs before the
//! declaration reads `Any`, as in raku.

use crate::gc::Gc;
use crate::opcode::CompiledCode;
use crate::runtime::Interpreter;
use crate::value::{ContainerCell, Value, ValueView};

/// One cell seeded by a hoisted registration, waiting for its declaration.
#[derive(Clone)]
pub(crate) struct HoistPendingCell {
    cell: Gc<ContainerCell>,
    /// The `unit_lexicals` bucket the cell was stored under.
    unit_key: String,
    /// The variable name (a scalar's without its sigil), the bucket's key.
    name: String,
    /// What the env held under the name before the cell: the enclosing
    /// variable a loop's or branch's exit puts back.
    shadowed: Option<Value>,
    /// What a sub of the scope stored in the cell before the declaration's
    /// reset emptied it.
    early: Option<Value>,
}

/// The value of `cell`, unless it is still the empty container of a variable
/// that nothing was stored in.
// Cost: O(1).
fn stored_early(cell: &Gc<ContainerCell>) -> Option<Value> {
    let value = Value::container_ref(cell.clone()).into_deref();
    let untouched = match value.view() {
        ValueView::Array(items, ..) => items.is_empty(),
        ValueView::Hash(map) => map.is_empty(),
        _ => value.is_nil() || value.is_any_type_object(),
    };
    (!untouched).then_some(value)
}

impl HoistPendingCell {
    /// What the variable holds after a declaration without an initializer.
    // Cost: O(1).
    pub(super) fn take_early(&mut self) -> Option<Value> {
        self.early.take().or_else(|| stored_early(&self.cell))
    }
}

impl Interpreter {
    /// Seed the cell for a hoisted sub's free variable `name` whose
    /// declaration in slot `slot` has not run yet in this entry of its scope:
    /// a fresh container (`Any`, or an empty `@`/`%`) the declaration later
    /// adopts. Returns the cell value the caller stores under `unit_key`, or
    /// `None` for a `&` code variable, which keeps the in-sequence capture.
    // Cost: O(p), p = pending hoist cells (bounded by distinct names).
    pub(super) fn seed_hoist_capture_cell(
        &mut self,
        slot: usize,
        name: &str,
        unit_key: &str,
    ) -> Option<Value> {
        // Scalar names carry no sigil here (`c` for `$c`).
        if name.starts_with('&') {
            return None;
        }
        let init = if name.starts_with('@') {
            Value::real_array(Vec::new())
        } else if name.starts_with('%') {
            Value::hash(crate::value::ValueMap::default())
        } else {
            Value::package(crate::symbol::wk::any())
        };
        let boxed = init.into_container_ref();
        let ValueView::ContainerRef(cell) = boxed.view() else {
            return None;
        };
        // A second hoisted sub of the scope finds the first one's cell there.
        let current = self.env().get(name).cloned();
        let shadowed = match self.shadowed_by_hoist_cell(current.as_ref()) {
            Some(before) => before,
            None => current,
        };
        self.locals[slot] = boxed.clone();
        self.env_mut().insert(name.to_string(), boxed.clone());
        // A re-entered scope (a loop body) seeds again before an earlier
        // seed's declaration ran (`my $x;` without an initializer never
        // adopts): the new cell supersedes it, which keeps this list bounded
        // by the distinct names awaiting a declaration.
        self.lexicals
            .hoist_pending_cells
            .retain(|p| !(p.name == name && p.unit_key == unit_key));
        self.lexicals.hoist_pending_cells.push(HoistPendingCell {
            cell: (*cell).clone(),
            unit_key: unit_key.to_string(),
            name: name.to_string(),
            shadowed,
            early: None,
        });
        Some(boxed)
    }

    /// When `current`, an env value, is a pending hoist cell: what the env held
    /// under that name before the hoisted registration put the cell there.
    // Cost: O(1) while nothing is pending, else O(p), p = pending hoist cells.
    pub(super) fn shadowed_by_hoist_cell(&self, current: Option<&Value>) -> Option<Option<Value>> {
        if self.lexicals.hoist_pending_cells.is_empty() {
            return None;
        }
        let cell = current?.as_container_ref()?;
        self.lexicals
            .hoist_pending_cells
            .iter()
            .find(|p| Gc::ptr_eq(&p.cell, &cell))
            .map(|p| p.shadowed.clone())
    }

    /// The pending hoist cell `slot` already holds, if any: a second hoisted
    /// sub reading the same not-yet-declared variable must share the first
    /// one's cell, or the first is left holding a cell no declaration adopts.
    // Cost: O(p), p = pending hoist cells.
    pub(super) fn pending_hoist_cell_at(&self, slot: usize) -> Option<Value> {
        let cur = self.locals.get(slot)?;
        self.lexicals
            .cell_is_hoist_pending_at(cur)
            .then(|| cur.clone())
    }

    /// Whether `slot` holds a cell a hoisted sub seeded for a declaration
    /// that has not run yet: that declaration's store has to adopt it
    /// (`exec_set_local_op_hoisted`), so it takes the general store.
    ///
    /// Asked per slot, not as "any cell pending anywhere": a seed whose
    /// declaration never adopts it (`my $x;` with no initializer, or one in
    /// a module's mainline) stays on the list for the rest of the process,
    /// and the program-wide question then sent every declaration of every
    /// later program text to the general store (`use JSON::Fast` made each
    /// `my $x = $v` ~4x as costly, #18020).
    // Cost: O(1) while nothing is pending or the slot holds no container;
    // else O(p), p = pending hoist cells.
    #[inline]
    pub(super) fn slot_holds_hoist_pending_cell(&self, slot: usize) -> bool {
        !self.lexicals.hoist_pending_cells.is_empty()
            && self
                .locals
                .get(slot)
                .is_some_and(|cur| self.lexicals.cell_is_hoist_pending_at(cur))
    }

    /// Before a declaration's store into `slot`: take the pending hoist cell
    /// the slot still holds, if any.
    // Cost: O(p), p = pending hoist cells (sub calls that precede a free
    // variable's declaration; 0 in ordinary code, which never gets here).
    pub(super) fn take_hoist_pending_cell(&mut self, slot: usize) -> Option<HoistPendingCell> {
        let ValueView::ContainerRef(cur) = self.locals.get(slot)?.view() else {
            return None;
        };
        let pos = self
            .lexicals
            .hoist_pending_cells
            .iter()
            .position(|p| Gc::ptr_eq(&p.cell, &cur))?;
        Some(self.lexicals.hoist_pending_cells.swap_remove(pos))
    }

    /// A declaration's binding reset (`SetVarDynamic`) of `slot`: when the
    /// slot holds a pending hoist cell, reset the cell's content instead of
    /// replacing it, and report that the cell was kept.
    // Cost: O(p), p = pending hoist cells.
    pub(super) fn reset_hoist_pending_cell(
        &mut self,
        code: &CompiledCode,
        slot: usize,
        name: &str,
        default: &Value,
    ) -> bool {
        let Some(ValueView::ContainerRef(cur)) = self.locals.get(slot).map(Value::view) else {
            return false;
        };
        let Some(pending) = self
            .lexicals
            .hoist_pending_cells
            .iter_mut()
            .find(|p| Gc::ptr_eq(&p.cell, &cur))
        else {
            return false;
        };
        pending.early = stored_early(&pending.cell);
        Value::store_through_cell(&pending.cell, default);
        let boxed = Value::container_ref(pending.cell.clone());
        self.mark_fresh_held_slot_cell_declared_untyped(code, slot, &boxed, name);
        self.env_mut().insert(name.to_string(), boxed);
        true
    }

    /// Seed the declared type object `seed` of a typed declaration whose
    /// `slot` holds a pending hoist cell in that cell, and report that it did.
    // Cost: O(p), p = pending hoist cells.
    pub(super) fn seed_pending_hoist_cell(&self, slot: usize, seed: &Value) -> bool {
        let Some(ValueView::ContainerRef(cur)) = self.locals.get(slot).map(Value::view) else {
            return false;
        };
        let pending = self
            .lexicals
            .hoist_pending_cells
            .iter()
            .any(|p| Gc::ptr_eq(&p.cell, &cur));
        if pending {
            Value::store_through_cell(&cur, seed);
        }
        pending
    }

    /// After the declaration's store into `slot`: put its value into the
    /// pending cell and the cell back into the slot, so the hoisted sub keeps
    /// reading the declaration's own container.
    // Cost: O(1).
    pub(super) fn adopt_hoist_pending_cell(
        &mut self,
        code: &CompiledCode,
        slot: usize,
        pending: HoistPendingCell,
        is_bind: bool,
    ) {
        // A `:=` declaration binds the name to a container of its own; drop
        // the seeded entry so the in-sequence registration captures that
        // binding as it did before (#9911 covers assignment declarations).
        if is_bind {
            self.lexicals.drop_hoist_store_entry(&pending);
            return;
        }
        let new = self.locals[slot].clone();
        if let ValueView::ContainerRef(c) = new.view() {
            // The store boxed the variable in a cell of its own. Whoever took
            // the sub before the declaration ran (a routine-nested sub's
            // alias, #13890; a `&f` value) holds the seeded cell, so that cell
            // takes the value and what the store decided about writing it, and
            // goes back to the slot.
            if !Gc::ptr_eq(&c, &pending.cell) {
                let value = c.lock().unwrap().clone();
                Value::store_through_cell(&pending.cell, &value);
                if let Some(decision) = c.binding_decision() {
                    pending.cell.set_binding_decision(decision);
                }
                let boxed = Value::container_ref(pending.cell.clone());
                self.register_held_slot_cell_constraint(code, slot, &boxed, &pending.name);
                self.mark_fresh_held_slot_cell_declared_untyped(code, slot, &boxed, &pending.name);
                self.locals[slot] = boxed.clone();
                self.env_mut().insert(pending.name, boxed);
                return;
            }
            // The store went through the seeded cell: it is the declaration's
            // container, and says what that would (#13900).
            self.mark_fresh_held_slot_cell_declared_untyped(code, slot, &new, &pending.name);
            return;
        }
        // A variable with a non-boxable type constraint must stay unboxed (see
        // `type_constrained_unboxable`); drop the seeded entry so the sub keeps
        // the in-sequence capture's (skip) behavior rather than a stale `Any`.
        if self.type_constrained_unboxable_at(code, slot, &pending.name) {
            self.lexicals.drop_hoist_store_entry(&pending);
            return;
        }
        Value::store_through_cell(&pending.cell, &new);
        // A sigilless term bound to a value: the cell is no container of the
        // program (`cell_of_captured_local`).
        if pending.name.starts_with('\\') {
            super::vm_check_read_only_binding::mark_term_value_cell(&pending.cell);
        }
        let boxed = Value::container_ref(pending.cell.clone());
        // The cell is the variable from here on: a store that reaches it by
        // name from another frame (an `EVAL` in the sub, #13746) checks the
        // cell's constraint, not a record of the frame it runs in.
        self.register_held_slot_cell_constraint(code, slot, &boxed, &pending.name);
        // ...and, untyped, says so to an integer atomic reaching it through an
        // alias, as the declaration's own container would (#13900).
        self.mark_fresh_held_slot_cell_declared_untyped(code, slot, &boxed, &pending.name);
        self.locals[slot] = boxed.clone();
        self.env_mut().insert(pending.name, boxed);
    }

    /// Before a mainline declaration's store into `slot`: the cell a mainline
    /// sub captured for this variable, when the slot still holds it. That is
    /// a same-scope re-declaration of a captured name -- the run-time half of
    /// a binding declaration the BEGIN prologue split (#11263): its static
    /// half ran first and the prologue's subs captured that.
    // Cost: O(1), one hash probe of the mainline capture bucket; O(p + v)
    // when the slot holds the captured cell, p = sub plans of `code`, v =
    // their free variables.
    pub(super) fn mainline_capture_at(&self, code: &CompiledCode, slot: usize) -> Option<Value> {
        if self.lexicals.unit_lexicals.read().is_empty() || !self.vardecl_context().get() {
            return None;
        }
        let eval_key = self.eval_unit_declaring_key();
        if eval_key.is_none() && (!self.routine_stack().is_empty() || self.block_scope_depth() != 0)
        {
            return None;
        }
        let cur = self.locals.get(slot)?;
        let ValueView::ContainerRef(cell) = cur.view() else {
            return None;
        };
        let name = code.locals.get(slot)?;
        let captured = self
            .lexicals
            .unit_lexicals
            .read()
            .get(
                eval_key
                    .as_deref()
                    .unwrap_or(crate::runtime::MAINLINE_UNIT_KEY),
            )?
            .get(name)?
            .clone();
        let ValueView::ContainerRef(captured_cell) = captured.view() else {
            return None;
        };
        if !Gc::ptr_eq(&cell, &captured_cell) {
            return None;
        }
        // The slot must be the declaration a sub captured, not another scope's
        // same-named slot that a block exit's by-name restore
        // (`pop_loop_local_scope`) filled with the captured cell: a later
        // sibling block's `my $q` is a fresh binding, and taking it for a
        // re-declaration dropped the capture, so the sub read the block's
        // `$q` from then on (ADR-12529 phase 3).
        let captured_here = code.sub_decl_plans.iter().any(|plan| {
            plan.free_var_decl_slots
                .iter()
                .any(|&(_, decl)| decl as usize == slot)
        });
        captured_here.then(|| cur.clone())
    }

    /// After the store [`Self::mainline_capture_at`] saw coming: when it
    /// replaced the captured cell (a `:=` binds the name to a container of
    /// its own), the capture follows the new binding.
    // Cost: O(1).
    pub(super) fn follow_mainline_redeclaration(
        &mut self,
        code: &CompiledCode,
        slot: usize,
        captured: Value,
    ) {
        let Some(name) = code.locals.get(slot).cloned() else {
            return;
        };
        let new = self.locals[slot].clone();
        if let (ValueView::ContainerRef(a), ValueView::ContainerRef(b)) =
            (new.view(), captured.view())
            && Gc::ptr_eq(&a, &b)
        {
            return;
        }
        // A binding to a bare value (an Array, a Proxy) is not boxed here: a
        // cell around it would change what the name holds (a Proxy would stop
        // running STORE). The capture is dropped instead, and the subs resolve
        // the name the way they did before they captured it.
        let entry = new.is_container_ref().then_some(new);
        let key = self.eval_unit_declaring_key();
        self.lexicals.unit_lexicals_write(|table| {
            if let Some(bucket) =
                table.get_mut(key.as_deref().unwrap_or(crate::runtime::MAINLINE_UNIT_KEY))
            {
                match entry {
                    Some(v) => {
                        bucket.insert(name, v);
                    }
                    None => {
                        bucket.remove(&name);
                    }
                }
            }
        });
    }
}

impl crate::runtime::lexical_state::LexicalState {
    /// Record `cell`, a BEGIN-time capture of the unit-mainline scalar `name`
    /// made before its declaration ran, as the container that declaration
    /// adopts (ADR-19885): the declaration's reset and store then go through
    /// it, as they do for a hoisted sub's seeded cell.
    // Cost: O(p), p = pending hoist cells.
    pub(super) fn note_begin_time_cell(&mut self, cell: &Value, name: &str) {
        let ValueView::ContainerRef(cell) = cell.view() else {
            return;
        };
        if self
            .hoist_pending_cells
            .iter()
            .any(|p| Gc::ptr_eq(&p.cell, &cell))
        {
            return;
        }
        self.hoist_pending_cells.push(HoistPendingCell {
            cell: (*cell).clone(),
            unit_key: String::new(),
            name: name.to_string(),
            shadowed: None,
            early: None,
        });
    }

    /// Whether `cur` is a container cell on the pending hoist list: a tag
    /// probe first, so a slot holding a plain value costs no view decode.
    // Cost: O(1) unless `cur` is a container, else O(p), p = pending cells.
    #[inline]
    fn cell_is_hoist_pending_at(&self, cur: &Value) -> bool {
        let Some(cell) = cur.as_container_ref() else {
            return false;
        };
        self.hoist_pending_cells
            .iter()
            .any(|p| Gc::ptr_eq(&p.cell, &cell))
    }

    /// Whether `cell` is one a hoisted sub seeded for a declaration that has
    /// not run yet.
    // Cost: O(p), p = pending hoist cells.
    pub(super) fn is_hoist_pending_cell(&self, cell: &Gc<ContainerCell>) -> bool {
        self.hoist_pending_cells
            .iter()
            .any(|p| Gc::ptr_eq(&p.cell, cell))
    }
}

impl crate::runtime::lexical_state::LexicalState {
    /// Take a seeded cell out of the unit store: its declaration did not
    /// adopt it.
    // Cost: O(1).
    fn drop_hoist_store_entry(&mut self, pending: &HoistPendingCell) {
        self.unit_lexicals_write(|table| {
            if let Some(bucket) = table.get_mut(&pending.unit_key) {
                bucket.remove(&pending.name);
            }
        });
    }
}
