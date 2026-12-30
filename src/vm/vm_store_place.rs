//! The place a named element store writes (ADR-14632).
//!
//! An element store (`@a[$i] = $v`, `%h<k> = $v`) resolves its target once,
//! at the start of the store. A local the running code declares, whose reads
//! already compile to `GetLocal`, is a [`StorePlace::Slot`]; anything else
//! (a free variable, an aliased target, an `our` or package variable, an
//! `EVAL`'d or symbolic name, a dynamic, an attribute) is
//! [`StorePlace::Named`].
//!
//! A `Slot` store mutates the slot and keeps the env mirror pointing at the
//! same container (§2.3); it never reads the mirror.
//! `MUTSU_STORE_PLACE_CHECK=1` compares, at every store with a `Slot` place,
//! the container the slot holds with the one the by-name resolution reaches,
//! and reports each disagreement on stderr: it names a writer that replaced
//! one copy of the binding and not the other (§2.4).
//! `MUTSU_STORE_PLACE_CHECK=all` also reports every store that agrees.
//! The check covers the stores that reach these bodies; the element-store
//! fast lanes (`vm_var_assign_element_fast`, `_hash_fast`, `_nested_fast`)
//! answer most plain stores before them.

use crate::opcode::{CompiledCode, OpCode};
use crate::runtime::Interpreter;
use crate::symbol::Symbol;
use crate::value::{Value, ValueView};

/// Where a named element store finds its container (ADR-14632 §2.1).
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum StorePlace {
    /// A local the running code declares; `slot` indexes `locals`.
    Slot { slot: usize },
    /// A target the store resolves by name.
    Named,
}

/// What `MUTSU_STORE_PLACE_CHECK` asks for: `0` nothing (unset or `0`), `1`
/// the disagreements, `2` every `Slot` store (`all`), so a run can show the
/// check was reached at all.
// Cost: O(1) after the first call.
fn store_place_check_level() -> u8 {
    static LEVEL: std::sync::OnceLock<u8> = std::sync::OnceLock::new();
    *LEVEL.get_or_init(
        || match std::env::var("MUTSU_STORE_PLACE_CHECK").as_deref() {
            Err(_) | Ok("0") | Ok("") => 0,
            Ok("all") => 2,
            Ok(_) => 1,
        },
    )
}

/// How the slot's container and the by-name container compare.
// Cost: O(1).
fn agreement(slot: &Value, named: Option<&Value>) -> Option<&'static str> {
    let Some(named) = named else {
        return Some("name-unbound");
    };
    match (slot.view(), named.view()) {
        (ValueView::Array(a, _), ValueView::Array(b, _)) => {
            (!crate::gc::Gc::ptr_eq(&a, &b)).then_some("array-node-differs")
        }
        (ValueView::Hash(a), ValueView::Hash(b)) => {
            (!crate::gc::Gc::ptr_eq(&a, &b)).then_some("hash-node-differs")
        }
        (ValueView::Array(..) | ValueView::Hash(_), _)
        | (_, ValueView::Array(..) | ValueView::Hash(_)) => Some("kind-differs"),
        _ if slot.same_variant(named) => None,
        _ => Some("value-differs"),
    }
}

/// The representation a check report names: the variant for the aggregate
/// shapes a store distinguishes, the type name otherwise.
// Cost: O(1).
fn shape(value: &Value) -> &'static str {
    match value.view() {
        ValueView::Array(_, kind) if kind.is_lazy() => "Array(lazy)",
        ValueView::Array(..) => "Array",
        ValueView::Hash(_) => "Hash",
        ValueView::LazyList(_) => "LazyList",
        ValueView::Seq(_) => "Seq",
        ValueView::Range(..)
        | ValueView::RangeExcl(..)
        | ValueView::RangeExclStart(..)
        | ValueView::RangeExclBoth(..)
        | ValueView::GenericRange { .. } => "Range",
        _ => crate::runtime::utils::value_type_name(value),
    }
}

impl Interpreter {
    /// The place a named element store into `name` targets: its declaring
    /// slot when the running code declares it, its reads go through that slot,
    /// no sigilless alias redirects it and no cross-thread lane answers its
    /// read; else the name (ADR-14632 §2.1).
    // Cost: O(1).
    pub(super) fn store_place(
        &self,
        code: &CompiledCode,
        target_slot: Option<u32>,
        aliased: bool,
        name: &str,
    ) -> StorePlace {
        let Some((_, slot)) = self.store_decl(code, target_slot, aliased) else {
            return StorePlace::Named;
        };
        let lane_may_answer = self.io.is_thread_clone()
            || (name.starts_with(['@', '%'])
                && crate::runtime::shared_store::atomic_lane_entries_exist());
        if lane_may_answer || !crate::env::is_plain_user_lexical(name) {
            return StorePlace::Named;
        }
        StorePlace::Slot { slot }
    }

    /// Under `MUTSU_STORE_PLACE_CHECK`, report a `Slot` place whose slot does
    /// not hold the container the by-name resolution reaches for `name`
    /// (ADR-14632 §2.4). Inert when the variable is unset.
    // Cost: O(1) when unset; else the by-name read, O(d), d = the env tiers
    // walked.
    pub(super) fn check_store_place(&self, place: StorePlace, name: &str) {
        let StorePlace::Slot { slot } = place else {
            return;
        };
        let level = store_place_check_level();
        if level == 0 {
            return;
        }
        let in_slot = self.locals[slot].deref_container();
        let named = self
            .get_env_with_main_alias(name)
            .map(|v| v.deref_container());
        let kind = match agreement(&in_slot, named.as_ref()) {
            Some(kind) => kind,
            None if level == 2 => "agrees",
            None => return,
        };
        {
            eprintln!(
                "store-place-check: {kind} {name} slot={slot} line={} slot_value={} named_value={}",
                self.cur_source_line,
                shape(&in_slot),
                named.as_ref().map_or("-", shape),
            );
        }
    }

    // The store body's container accesses (ADR-14632 §2.2). Each one takes the
    // place so the body names no lookup itself. A `Slot` place reads and
    // mutates the slot; a write that replaces its container also updates the
    // env mirror, so the by-name readers that remain see it (§2.3). A `Named`
    // place answers what the by-name call it replaced answered.

    /// [`Self::place_env_get`] for a store that already holds its target
    /// name's `Symbol`. The store bodies consult the target dozens of times
    /// per element store; the `&str` form interned the name on every one
    /// (21 interns per `%memo{$k} = [...]` on a captured hash).
    // Cost: O(1) for a `Slot` place; else O(d), d = the env tiers walked.
    pub(super) fn place_env_get_sym(&self, place: StorePlace, sym: Symbol) -> Option<&Value> {
        match place {
            StorePlace::Slot { slot } => self.locals.get(slot),
            StorePlace::Named if sym == crate::symbol::wk::self_() => self
                .frame_invocant_ref()
                .or_else(|| self.env().get_sym(sym)),
            StorePlace::Named => self.env().get_sym(sym),
        }
    }

    /// [`Self::place_env_get_mut`] keyed by the target's `Symbol`.
    // Cost: as `place_env_get_mut`.
    pub(super) fn place_env_get_mut_sym(
        &mut self,
        place: StorePlace,
        sym: Symbol,
    ) -> Option<&mut Value> {
        match place {
            StorePlace::Slot { slot } => self.locals.get_mut(slot),
            StorePlace::Named
                if sym == crate::symbol::wk::self_() && self.frame_invocant_ref().is_some() =>
            {
                self.frame_invocant_mut()
            }
            StorePlace::Named => self.env_mut().get_mut_sym(sym),
        }
    }

    /// The store's target: the slot of a `Slot` place, else through the read
    /// precedence (`get_env_with_main_alias_sym`: unit lexical, `our` mirror,
    /// env). `sym` is `name`'s symbol.
    // Cost: O(1) for a `Slot` place; else O(d), d = the env tiers walked,
    // plus the store probes.
    pub(super) fn place_get_sym(
        &self,
        place: StorePlace,
        name: &str,
        sym: Symbol,
    ) -> Option<Value> {
        match place {
            StorePlace::Slot { slot } => self.locals.get(slot).cloned(),
            StorePlace::Named => self.get_env_with_main_alias_sym(name, sym),
        }
    }

    /// The store's target as stored: the slot of a `Slot` place, else
    /// `self.env().get(name)`.
    // Cost: O(1) for a `Slot` place; else O(d), d = the env tiers walked.
    pub(super) fn place_env_get(&self, place: StorePlace, name: &str) -> Option<&Value> {
        match place {
            StorePlace::Slot { slot } => self.locals.get(slot),
            StorePlace::Named => self.place_env_get_sym(place, Symbol::intern(name)),
        }
    }

    /// Whether the store's target is bound: always for a declared slot, else
    /// `env().contains_key`.
    // Cost: O(1) for a `Slot` place; else O(d), d = the env tiers walked.
    pub(super) fn place_env_bound(&self, place: StorePlace, name: &str) -> bool {
        match place {
            StorePlace::Slot { .. } => true,
            StorePlace::Named if name == "self" => {
                self.frame_invocant_ref().is_some() || self.env().contains_key(name)
            }
            StorePlace::Named => self.env().contains_key(name),
        }
    }

    /// The store's target, mutably: the slot of a `Slot` place, else the
    /// running frame's env entry.
    // Cost: O(1) for a `Slot` place; else O(d), d = the env tiers walked (a
    // parent tier's entry is copied into the running one).
    pub(super) fn place_env_get_mut(
        &mut self,
        place: StorePlace,
        name: &str,
    ) -> Option<&mut Value> {
        match place {
            StorePlace::Slot { slot } => self.locals.get_mut(slot),
            StorePlace::Named => self.place_env_get_mut_sym(place, Symbol::intern(name)),
        }
    }

    /// Replace the store's target with `value`, binding it in the running
    /// frame's env (and the slot of a `Slot` place).
    // Cost: O(1) expected.
    pub(super) fn place_env_insert(&mut self, place: StorePlace, name: &str, value: Value) {
        if let StorePlace::Slot { slot } = place {
            self.locals[slot] = value.clone();
        }
        // `self` is the frame record's (ADR-14843).
        if !self.store_invocant_by_name(name, &value) {
            self.env_mut().insert(name.to_string(), value);
        }
    }

    /// Replace the store's target with `value` through the write precedence
    /// (`set_env_with_main_alias`), and in the slot of a `Slot` place.
    // Cost: O(d), d = the env tiers walked, plus the store probes.
    pub(super) fn place_set(&mut self, place: StorePlace, name: &str, value: Value) {
        if let StorePlace::Slot { slot } = place {
            self.locals[slot] = value.clone();
        }
        self.set_env_with_main_alias(name, value);
    }

    /// The container the store mutates, through its binding cell: the slot of
    /// a `Slot` place, else `env_root_descended_mut_tracked`'s precedence.
    /// `cell_addr` reports the outermost cell stepped through.
    // Cost: O(c) for a `Slot` place, c = cells descended; else
    // O(d + c), d = the env tiers walked.
    pub(super) fn place_root_mut_tracked(
        &mut self,
        place: StorePlace,
        name: &str,
        cell_addr: &mut Option<usize>,
    ) -> Option<crate::value::PlaceMut<'_>> {
        match place {
            StorePlace::Slot { slot } => {
                let root = self.locals.get_mut(slot)? as *mut Value;
                // SAFETY: `root` points into `self.locals`, which nothing else
                // borrows while the returned reference is held; a cell the
                // slot holds is edited through `PlaceMut` (see
                // `value::cell_edit`).
                Some(unsafe {
                    crate::vm::vm_var_assign_index_named::place_mut_from_root(root, cell_addr)
                })
            }
            StorePlace::Named if name == "self" && self.frame_invocant_ref().is_some() => {
                let root = self.frame_invocant_mut()? as *mut Value;
                // SAFETY: `root` points into the routine stack's record,
                // which nothing else borrows while the returned reference is
                // held; a descended pointer points into a cell the record's
                // value keeps alive (see `place_mut_from_root`).
                Some(unsafe {
                    crate::vm::vm_var_assign_index_named::place_mut_from_root(root, cell_addr)
                })
            }
            StorePlace::Named => self.env_root_descended_mut_tracked(name, cell_addr),
        }
    }

    /// [`Self::place_root_mut_tracked`] without the cell report.
    // Cost: as `place_root_mut_tracked`.
    pub(super) fn place_root_mut(
        &mut self,
        place: StorePlace,
        name: &str,
    ) -> Option<crate::value::PlaceMut<'_>> {
        self.place_root_mut_tracked(place, name, &mut None)
    }

    /// Point the env mirror of a `Slot` place's variable at the slot's value
    /// when it holds another one (§2.3): a store that rebuilt the container
    /// left the mirror on the old node. A cell in the slot is shared with the
    /// mirror already, and a name the env does not bind has no mirror.
    // Cost: O(d), d = the env tiers walked, plus the store probes on a write.
    fn mirror_slot_to_env(&mut self, slot: usize, name: &str) {
        let value = self.locals[slot].clone();
        if value.is_container_ref() {
            return;
        }
        let same = match (self.env().get(name).map(Value::view), value.view()) {
            (None, _) => return,
            (Some(ValueView::Array(a, _)), ValueView::Array(b, _)) => crate::gc::Gc::ptr_eq(&a, &b),
            (Some(ValueView::Hash(a)), ValueView::Hash(b)) => crate::gc::Gc::ptr_eq(&a, &b),
            _ => false,
        };
        if !same {
            self.set_env_with_main_alias(name, value);
        }
    }

    // The dual store's reconciliation (ADR-14632 §1.2). For a `Named` place
    // the body keeps the container in the env and copies it to and from the
    // slot around a store. For a `Slot` place the slot is the home: nothing is
    // copied into it, and after the store the env mirror is pointed at it.

    /// Before the store: when the env holds no live container for `name`
    /// (unbound, or a hoisted `Nil` / type-object placeholder), mirror the
    /// slot's value into it, so the store does not autovivify over a container
    /// that lives only in the slot (`my %s is SetHash = <a>`). Nothing for a
    /// `Slot` place, whose store works on the slot.
    // Cost: O(d), d = the env tiers walked, plus the slot search when the
    // store holds no slot (O(1) expected).
    pub(super) fn place_pull_slot(
        &mut self,
        place: StorePlace,
        code: &CompiledCode,
        slot_hint: Option<u32>,
        name: &str,
    ) {
        if let StorePlace::Slot { .. } = place {
            return;
        }
        let env_needs_slot_pull = match self.place_env_get(place, name).map(Value::view) {
            None => true,
            Some(ValueView::Nil) | Some(ValueView::Package(_)) => true,
            Some(_) => false,
        };
        if env_needs_slot_pull && let Some(slot) = self.resolve_local_slot(code, slot_hint, name) {
            let slot_val = self.locals[slot].clone();
            // Only override an existing env placeholder with a real container;
            // when env lacks the key entirely, mirror the slot as before.
            if !self.place_env_bound(place, name)
                || !matches!(slot_val.view(), ValueView::Nil | ValueView::Package(_))
            {
                self.place_set(place, name, slot_val);
            }
        }
    }

    /// After the store: copy the env's container for `name` into its slot;
    /// for a `Slot` place, point the env mirror at the slot's container.
    // Cost: O(d), d = the env tiers walked, plus the slot search when the
    // store holds no slot (O(1) expected).
    pub(super) fn place_sync_slot(
        &mut self,
        place: StorePlace,
        code: &CompiledCode,
        slot_hint: Option<u32>,
        name: &str,
    ) {
        if let StorePlace::Slot { slot } = place {
            self.mirror_slot_to_env(slot, name);
            return;
        }
        if let Some(slot) = self.resolve_local_slot(code, slot_hint, name)
            && let Some(updated) = self.place_env_get(place, name).cloned()
        {
            self.locals[slot] = updated;
        }
    }

    /// After the store: write `value` into `name`'s slot
    /// (`write_local_slot_or_name`), and for a `Slot` place the env mirror.
    // Cost: O(1) with a slot hint; else the slot search, O(1) expected.
    pub(super) fn place_write_slot(
        &mut self,
        place: StorePlace,
        code: &CompiledCode,
        slot_hint: Option<u32>,
        name: &str,
        value: Value,
    ) {
        if let StorePlace::Slot { slot } = place {
            self.locals[slot] = value;
            self.mirror_slot_to_env(slot, name);
            return;
        }
        self.write_local_slot_or_name(code, slot_hint, name, value);
    }

    /// Before a chained store mutates the env's container: drop the slot's
    /// copy of it when `release` says so, so the container's node is held
    /// once and `Gc::make_mut` mutates it in place instead of cloning it.
    /// The store's closing [`Self::place_sync_slot`] puts it back. Nothing
    /// for a `Slot` place, whose store mutates the slot's own node.
    // Cost: O(1) expected (the slot search).
    pub(super) fn place_release_slot_copy(
        &mut self,
        place: StorePlace,
        code: &CompiledCode,
        name: &str,
        release: impl Fn(&Value) -> bool,
    ) {
        if let StorePlace::Slot { .. } = place {
            return;
        }
        if let Some(slot) = self.find_local_slot(code, name)
            && release(&self.locals[slot])
        {
            self.locals[slot] = Value::NIL;
        }
    }

    /// The `IndexAssignExprNamed` / `IndexAssignLocal` store: `target_slot` is
    /// the local the compiler resolved the target to, `None` for a name it did
    /// not. Stack: `[value, index]` (or `[index, value]` with `index_first`,
    /// `[index, element, rhs]` with `concat_append`) → `[result]`.
    // Cost: O(1) for a single index/key; O(k) for a slice (see
    // exec_index_assign_expr_named_op). With `concat_append`, plus the append:
    // amortized O(m) in place, m = chars of the RHS, or O(n + m) when the
    // element's string is shared or a gate declines, n = chars already in the
    // element (see exec_index_concat_append_op).
    #[allow(clippy::too_many_arguments)]
    pub(crate) fn exec_index_assign_store(
        &mut self,
        code: &CompiledCode,
        ip: usize,
        name_idx: u32,
        target_slot: Option<u32>,
        is_positional: bool,
        index_first: bool,
        concat_append: bool,
        element_share: bool,
    ) -> Result<(), crate::value::RuntimeError> {
        self.refuse_type_object_attribute(code.const_sym(name_idx))?;
        let appended_in_place = concat_append
            && self.exec_index_concat_append_op(code, name_idx, is_positional, target_slot)?;
        if appended_in_place {
            return Ok(());
        }
        if index_first && self.stack.len() >= 2 {
            let top = self.stack.len() - 1;
            self.stack.swap(top, top - 1);
        }
        // A raw BOOT scalar box stored as an element is its high-level value
        // (#12881). Only the value and the subscript sit on top of the stack.
        for slot in self.stack.iter_mut().rev().take(2) {
            if slot.is_boot_scalar_box() {
                *slot = slot.clone().hllize_for_binding();
            }
        }
        // `$c[$i] = $v` on a typed `CArray` held in a plain `$` local
        // (ADR-22471 amendment 1, D5), before the general store's layers.
        if is_positional
            && !concat_append
            && !element_share
            && let Some(result) = self.try_carray_store_lane(code, name_idx, target_slot)
        {
            let value = result?;
            self.stack.truncate(self.stack.len() - 2);
            self.stack.push(value);
            return Ok(());
        }
        // `$s[0] := v` is the type object's own `BIND-POS`, which vivifies
        // nothing.
        let binds_position = is_positional
            && self
                .stack
                .iter()
                .nth_back(1)
                .is_some_and(Self::is_bind_index_value);
        let vivified = if binds_position {
            None
        } else {
            self.vivify_typed_scalar_at_top(code, name_idx, target_slot, is_positional)?
        };
        let stored = self.exec_index_assign_into_container(
            code,
            ip,
            (name_idx, target_slot),
            is_positional,
            element_share,
            binds_position,
        );
        self.settle_vivified(code, name_idx, target_slot, vivified, stored)
    }

    /// [`Self::exec_index_assign_store`] once the variable holds a container.
    // Cost: as `exec_index_assign_store`.
    fn exec_index_assign_into_container(
        &mut self,
        code: &CompiledCode,
        ip: usize,
        (name_idx, target_slot): (u32, Option<u32>),
        is_positional: bool,
        element_share: bool,
        binds_position: bool,
    ) -> Result<(), crate::value::RuntimeError> {
        // The value of an element bind is what was bound (#18260).
        let bound = self.nested_bind_expression_value(1);
        let seat = (binds_position && bound.is_none())
            .then(|| self.bound_position())
            .flatten();
        // A private aggregate attribute's slot is refreshed from the cell and
        // written back only when the store rebound it (ADR-18356 D2); any
        // other target takes the by-name snapshot and mirror.
        let pre = self.attr_elem_op_prologue(code, name_idx, target_slot);
        // A user assignment form that takes an array or a hash answers the
        // whole store.
        if self.store_by_assign_form(code, ip, name_idx, target_slot, &[is_positional])? {
            self.attr_elem_op_epilogue(code, name_idx, pre);
            return Ok(());
        }
        // The refreshed attribute slot holds the attribute's own node: a
        // plain store writes into it in place (`try_lean_attr_element_store`).
        if pre.refreshed_slot()
            && let Some(slot) = target_slot
            && self.try_lean_attr_element_store(code, slot as usize, name_idx, is_positional)
        {
            self.attr_elem_op_epilogue(code, name_idx, pre);
            self.answer_bind_expression_value(bound);
            return Ok(());
        }
        if is_positional
            && !binds_position
            && self.try_named_seq_slice_store(code, name_idx, target_slot)?
        {
            self.attr_elem_op_epilogue(code, name_idx, pre);
            return Ok(());
        }
        let depth = self.stack.len();
        if let Err(err) = self.with_slip_root_as_list(code, name_idx, target_slot, |vm| {
            let held_key = match code.ops[ip] {
                OpCode::IndexAssignExprNamed { held_key, .. }
                | OpCode::IndexAssignLocal { held_key, .. } => held_key,
                _ => None,
            };
            vm.store_with_held_key(
                code,
                name_idx,
                is_positional,
                target_slot,
                element_share,
                held_key,
            )
        }) {
            // A refused store a handler may resume (#14153) leaves the stack
            // as before the op's two operands.
            if err.element_store_resume().is_some() {
                self.stack.truncate(depth.saturating_sub(2));
            }
            return Err(err);
        }
        if is_positional {
            self.answer_native_slice(code, name_idx, target_slot);
        }
        if let Some(at) = seat {
            self.answer_bound_element(code, (name_idx, target_slot), at);
        }
        self.attr_elem_op_epilogue(code, name_idx, pre);
        self.answer_bind_expression_value(bound);
        Ok(())
    }

    /// `(@a[1, 2] = 8, 9)` of a native array answers a native array, as the
    /// slice read does. The value of the store is on top of the stack.
    // Cost: O(1), O(k) for a slice of k elements of a native array.
    fn answer_native_slice(&mut self, code: &CompiledCode, name_idx: u32, slot: Option<u32>) {
        // One element of a native array is no list.
        let Some(ValueView::Array(items, crate::value::ArrayKind::List)) =
            self.stack.last().map(Value::view)
        else {
            return;
        };
        let root = match slot {
            Some(slot) => self.locals.get(slot as usize),
            None => self
                .env()
                .get(crate::vm::vm_value_helpers::const_str(code, name_idx)),
        };
        let Some(root) = root
            .filter(|root| root.with_deref(super::vm_shaped_bounds::is_native_array))
            .map(Value::deref_container)
        else {
            return;
        };
        let items = items.iter().map(Value::deref_container).collect();
        let answer = self.slice_result_value(&root, items);
        if let Some(top) = self.stack.last_mut() {
            *top = answer;
        }
    }

    /// [`Self::try_carray_store_intrinsic`] for a store whose target is a
    /// plain `$name` local (named without its sigil): the stack is `[value, index]`. `None` (stack
    /// untouched) for any other target, or a bind (its value is a marker pair).
    // Cost: O(1) to decline; else the intrinsic's role check and op.
    fn try_carray_store_lane(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
        target_slot: Option<u32>,
    ) -> Option<Result<Value, crate::value::RuntimeError>> {
        let slot = target_slot? as usize;
        let n = self.stack.len();
        if n < 2 || slot >= self.locals.len() {
            return None;
        }
        // A scalar variable's name is stored without its `$`.
        if !crate::vm::vm_value_helpers::const_str(code, name_idx)
            .as_bytes()
            .first()
            .is_some_and(|c| c.is_ascii_alphabetic() || *c == b'_')
        {
            return None;
        }
        let target = self.locals[slot].deref_container();
        if !matches!(target.view(), ValueView::Instance { .. }) {
            return None;
        }
        let (value, index) = (self.stack[n - 2].clone(), self.stack[n - 1].clone());
        if value.is_any_pair_value() {
            return None;
        }
        self.try_carray_store_intrinsic(&target, &index, &value)
    }
}
