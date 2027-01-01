//! The deferred vivification token's write path.
//!
//! A `:=` bind (or a `return-rw` operand) that reaches a not-yet-existent hash
//! key hands out a deferred `HashEntryRef` token instead of creating anything.
//! This module holds the two halves that turn a subscript into a step on that
//! token's path: [`crate::vm::vm_var_deferred_token::deferred_path_step`], which classifies one
//! subscript, and [`Interpreter::try_deferred_token_index_assign`], which
//! materializes a whole element assignment made through a variable that still
//! holds a token.
//!
//! See [`crate::value::EntryStep`] for why the steps are typed rather than
//! stringified.

use super::*;

/// The container of the element that `held`, what a variable's slot holds (a
/// deferred token, or a captured variable's cell of one), was bound to before
/// the element existed. `None` for any other value and while there is none.
// Cost: O(1) for any other value; else O(k), k = length of the token's path.
fn made_element_container(held: &Value) -> Option<Value> {
    let token = held.with_deref(Value::clone);
    if !matches!(token.view(), ValueView::HashEntryRef { eager: false, .. }) {
        return None;
    }
    token
        .hash_entry_locate()?
        .peek()
        .filter(Value::is_container_ref)
}

impl Interpreter {
    /// Element assignment through a variable that still holds a DEFERRED
    /// vivification token: `my %h; my $x := %h<g>; $x[0] = 'x'`.
    ///
    /// Neither the element nor the container that would hold it exists yet, so
    /// the ordinary handlers resolved the token to `Any` and assigned into
    /// nothing — the write was silently lost (`%h` stayed `{}`). Materialize
    /// both here: extend the token's path by the subscript chain, write through
    /// it (so each level is created as the container the next step asks for),
    /// and promote the bound variable to the shared `ContainerRef` cell
    /// installed at the token's own slot — the same materialization
    /// [`Interpreter::materialize_bound_slot_to_cell`] performs for a scalar
    /// write through a bound token. Afterwards the variable and the hash entry
    /// alias, so later writes through either side are mutually visible.
    ///
    /// `positional_flags` runs from the subscript closest to the variable
    /// outward, matching the stack layout every index-assign op shares:
    /// `[value, idx_outermost, ..., idx_innermost]` with the innermost on top.
    ///
    /// Returns `None` (leaving the stack untouched) for every shape it does not
    /// own: a non-token target, an already-materialized token, an eager token
    /// (its entry exists, so the ordinary resolve-and-assign path is correct),
    /// a `:=` bind RHS, or a slice/junction index.
    pub(super) fn try_deferred_token_index_assign(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
        target_slot: Option<u32>,
        positional_flags: &[bool],
    ) -> Option<Result<(), RuntimeError>> {
        let depth = positional_flags.len();
        if depth == 0 || self.stack.len() < depth + 1 {
            return None;
        }
        // By the constant pool's symbol, neither copied nor re-hashed: this
        // probe runs on EVERY element store and delete (#8069 measured the
        // owned copy it once made; the by-text slot probe re-hashed the name).
        // The slot the compiler resolved comes first: the name may be that of
        // an outer variable too (`-> $e is rw { my $e; $e[0] = 7 }`).
        let slot = match target_slot {
            Some(slot) => slot as usize,
            None => {
                let sym = code.const_sym(name_idx);
                match code.local_slots_of(sym).first() {
                    Some(slot) => *slot as usize,
                    None => {
                        self.settle_captured_element(sym);
                        return None;
                    }
                }
            }
        };
        let token = self.locals.get(slot)?.clone();
        // The element was made since, through another reference to it: the
        // variable takes the element's container, which the store then finds.
        if let Some(made) = made_element_container(&token) {
            self.rebind_slot_to_cell(code, slot, made);
            return None;
        }
        let ValueView::HashEntryRef { eager, .. } = token.view() else {
            return None;
        };
        // An eager token's entry already exists; resolving it is correct.
        if eager || !token.hash_entry_read().is_any_type_object() {
            return None;
        }
        let base = self.stack.len() - depth - 1;
        let raw_val = self.stack[base].clone();
        // A `:=` bind RHS arrives wrapped in a marker pair and installs a shared
        // cell at the element — a different mechanism, left to its own handler.
        if Self::is_bind_index_value(&raw_val) {
            return None;
        }
        // Indices, innermost (top of stack) first — the path order.
        let mut steps = Vec::with_capacity(depth);
        for (i, positional) in positional_flags.iter().enumerate() {
            let mut idx = self.stack[self.stack.len() - 1 - i].clone();
            // A `WhateverCode` position (`c[*-0] = v`) counts from the end of
            // a level that does not exist yet, i.e. of the empty Array the
            // walk-create builds there.
            if *positional && matches!(idx.view(), ValueView::Sub(_)) {
                idx = self.resolve_whatever_index_for_target(idx, None);
                crate::vm::vm_var_multidim_helpers::index_to_usize(&idx)?;
            }
            // A slice / junction subscript names several elements at once; the
            // deferred path addresses exactly one.
            if matches!(
                idx.view(),
                ValueView::Array(..)
                    | ValueView::Junction { .. }
                    | ValueView::Seq(..)
                    | ValueView::Slip(..)
                    | ValueView::Range(..)
                    | ValueView::RangeExcl(..)
                    | ValueView::RangeExclStart(..)
                    | ValueView::RangeExclBoth(..)
                    | ValueView::GenericRange { .. }
                    | ValueView::Whatever
            ) {
                return None;
            }
            steps.push(deferred_path_step(&idx, *positional));
        }

        // Extend the token's path by the whole chain and write through it: the
        // walk-create builds each level as the container its step asks for and
        // inserts the element, exactly as a deeper deferred bind would have.
        let ValueView::HashEntryRef { root, path, .. } = token.view() else {
            unreachable!("probed a HashEntryRef above")
        };
        let mut extended_path = path.clone();
        extended_path.extend(steps);
        let extended = Value::hash_entry_ref(root.clone(), extended_path);
        if let Err(refused) = self.write_missing_element(&extended, raw_val.clone()) {
            return Some(Err(refused));
        }

        // The token's own slot now holds the outermost created container:
        // promote the bound variable to a shared cell over it so the two alias.
        let created = token.hash_entry_locate().and_then(|t| t.peek())?;
        match self.materialize_bound_slot_to_cell(code, slot, created) {
            Ok(true) => {}
            Ok(false) => return None,
            Err(e) => return Some(Err(e)),
        }
        for _ in 0..depth + 1 {
            self.stack.pop();
        }
        self.stack.push(Self::itemize_value(raw_val));
        Some(Ok(()))
    }

    /// The captured variable `sym` was bound to an element that did not exist
    /// when this frame captured it. Once another closure has made the element,
    /// the variable is its container here too. An element that a store into
    /// the Hash or Array made (`%h<k> = 1`) is not the one it is bound to.
    // Cost: O(d), d = env tiers walked, for any other value; plus O(k), k =
    // length of the token's path.
    pub(super) fn settle_captured_element(&mut self, sym: Symbol) {
        if !self
            .env()
            .get_sym(sym)
            .is_some_and(Value::names_missing_element)
        {
            return;
        }
        // The cell every block that captured the variable shares goes on as its
        // binding cell; replacing it would cut this frame off from the others.
        let shared = sym.with_str(|name| self.unit_lexical_slot(name, Some(sym)));
        let Some(held) = shared.or_else(|| self.env().get_sym(sym).cloned()) else {
            return;
        };
        let made = held
            .with_deref(Value::clone)
            .hash_entry_locate()
            .filter(|terminal| terminal.peek().is_some_and(|made| made.is_container_ref()))
            .and_then(|terminal| terminal.promote());
        if let Some(container) = made {
            if let ValueView::ContainerRef(cell) = held.view() {
                Self::value_cell_of(&cell).store(container.clone());
            }
            self.env_mut().insert_sym(sym, container);
        }
    }

    /// What the `:=` of `value`, read from the variables `sources`, binds an
    /// element to, when that is an element that does not exist. For a slice
    /// (`%h<a b> := %h<c d>`) it is the list, when it holds such an element.
    // Cost: O(1) plus one env probe for a named source; O(n) for a list that no
    // variable names, n = its items.
    pub(super) fn missing_element_of_bind(&self, value: &Value, sources: &Value) -> Option<Value> {
        if value.names_missing_element() {
            return Some(value.clone());
        }
        // A variable is read here; its container goes into the element.
        let ValueView::Array(names, ..) = sources.view() else {
            return None;
        };
        let named = names.first().and_then(Value::as_str);
        let named = named.filter(|name| names.len() == 1 && !name.is_empty());
        let Some(name) = named else {
            let list = crate::vm::vm_call_helpers::unwrap_var_ref_value(value.clone());
            let holds_one = matches!(list.view(), ValueView::Array(items, ..)
                if items.iter().any(Value::names_missing_element));
            return holds_one.then_some(list);
        };
        self.env()
            .get(name)
            .filter(|held| held.names_missing_element())
            .cloned()
    }

    /// `bound`, an element that does not exist, was bound to an element just
    /// now (or each such item of a list, to those of a slice). When that is the element itself (`@a[0] := @a[0]`), or one bound to
    /// it, no container is left that a store could reach: it gets one here.
    // Cost: O(n * k), n = missing elements bound to each other, k = their paths;
    // for a list, that for every item.
    pub(crate) fn settle_self_bound_element(&mut self, bound: &Value) -> Result<(), RuntimeError> {
        if let ValueView::Array(items, ..) = bound.view() {
            let missing = items.iter().filter(|item| item.names_missing_element());
            let missing: Vec<Value> = missing.cloned().collect();
            return missing
                .iter()
                .try_for_each(|item| self.settle_self_bound_element(item));
        }
        if !bound.names_missing_element() {
            return Ok(());
        }
        let Some(terminal) = bound.deref_clone().hash_entry_locate() else {
            return Ok(());
        };
        let Some(held) = terminal.peek() else {
            return Ok(());
        };
        if !terminal.is_led_back_by(&held) {
            return Ok(());
        }
        if let ValueView::ContainerRef(cell) = held.view() {
            let cell = Self::value_cell_of(&cell);
            // The token in it leads nowhere.
            cell.store(Value::NIL);
            return self.store_first_element_value(&cell, &terminal, Value::NIL);
        }
        let cell = crate::gc::Gc::new(crate::value::ContainerCell::new(Value::NIL));
        self.store_first_element_value(&cell, &terminal, Value::NIL)?;
        terminal.insert(Value::container_ref(cell));
        Ok(())
    }

    /// What a `Nil` assigned through `bound` resets to when `bound` stands for
    /// an element that does not exist yet (`my $r := @a[5]; $r = Nil`): the
    /// default of the Array or Hash. `None` for anything else.
    // Cost: O(1) for anything else; O(k), k = path length.
    pub(crate) fn missing_element_nil(
        &mut self,
        bound: &Value,
    ) -> Result<Option<Value>, RuntimeError> {
        let token = match bound.view() {
            // `@a[5] andthen { $_ = Nil }` binds `$_` to a cell in a cell.
            ValueView::ContainerRef(cell) => match cell.load() {
                held if held.is_container_ref() => return self.missing_element_nil(&held),
                held => held,
            },
            ValueView::HashEntryRef { .. } => bound.clone(),
            _ => return Ok(None),
        };
        if !matches!(token.view(), ValueView::HashEntryRef { eager: false, .. }) {
            return Ok(None);
        }
        Ok(self
            .entry_terminal(&token)?
            .map(|terminal| terminal.unwritten_read()))
    }

    /// The element `key` of `target`, when it was bound to an element that did
    /// not exist (`@b[1] := %h<z>`, `my $l = (@a[5], 3)`), gets the container
    /// of that element before a store reads and writes it. A store through any
    /// other element leaves `target` as it is.
    // Cost: O(1), plus O(p) for such an element, p = length of its path.
    pub(super) fn settle_deferred_element(
        &mut self,
        target: &Value,
        key: &Value,
        is_positional: bool,
    ) -> Result<(), RuntimeError> {
        let structure = chain_read_guard(target);
        let target = target.deref_container();
        let target = target.descalarize();
        let index = positional_step(key, is_positional);
        let held = match (target.view(), index) {
            (ValueView::Array(items, _), Some(i)) => items.get(i).cloned(),
            (ValueView::Capture { positional, .. }, Some(i)) => positional.get(i).cloned(),
            (ValueView::Hash(map), None) => map.get(&entry_key(&map, key)).cloned(),
            _ => None,
        };
        drop(structure);
        let Some(held) = held else {
            return Ok(());
        };
        if let ValueView::ContainerRef(cell) = held.view() {
            if matches!(
                cell.load().view(),
                ValueView::HashEntryRef { eager: false, .. }
            ) {
                let seen = held.deref_container();
                Value::store_through_cell(&cell, &seen);
            }
            return Ok(());
        }
        if !matches!(held.view(), ValueView::HashEntryRef { eager: false, .. }) {
            return Ok(());
        }
        let Some(terminal) = self.entry_terminal(&held)? else {
            return Ok(());
        };
        if terminal.peek().is_none() {
            terminal.insert(Value::NIL);
        }
        let Some(container) = terminal.promote() else {
            return Ok(());
        };
        let _structure =
            crate::value::container_lock::ContainerStructGuard::acquire_for(None, target);
        match (target.view(), index) {
            (ValueView::Array(items, _), Some(i)) => {
                // SAFETY: aliased in-place mutation of a shared container; see
                // `gc_contents_mut`. No borrow into it is live across the write.
                let data = unsafe { crate::value::gc_contents_mut(&items) };
                data.replace_element(i, container);
            }
            (ValueView::Hash(map), None) => {
                // SAFETY: as above.
                let data = unsafe { crate::value::gc_contents_mut(&map) };
                data.map.insert(entry_key(&map, key), container);
            }
            _ => {}
        }
        Ok(())
    }

    /// `$l[0][0] = 8` where the element `key` of `target` is a container of
    /// its own that others hold too (`my $l = ($x, 3)`, `%l<q> := $x`) and has
    /// no value: the Array or Hash the next subscript needs goes into that
    /// container.
    // Cost: O(1), plus the construction of the new container.
    pub(super) fn vivify_element_cell(
        &mut self,
        target: &Value,
        key: &Value,
        is_positional: bool,
        next_positional: bool,
    ) -> Result<(), RuntimeError> {
        let structure = chain_read_guard(target);
        let target = target.deref_container();
        let index = positional_step(key, is_positional);
        let held = match (target.descalarize().view(), index) {
            (ValueView::Array(items, _), Some(i)) => items.get(i).cloned(),
            (ValueView::Capture { positional, .. }, Some(i)) => positional.get(i).cloned(),
            (ValueView::Hash(map), None) => map.get(&entry_key(&map, key)).cloned(),
            _ => None,
        };
        drop(structure);
        let Some(held) = held else {
            return Ok(());
        };
        let ValueView::ContainerRef(cell) = held.view() else {
            return self.vivify_hash_entry(target.descalarize(), key, &held, next_positional);
        };
        if held.is_immutable_element() {
            // A bare value (`@a.BIND-POS(0, Any)`): the store refuses it.
            return Ok(());
        }
        self.vivify_typed_cell(&held, next_positional, None)?;
        let seen = held.deref_container();
        let untyped = |seen: &Value| seen.is_nil() || seen.is_any_type_object();
        if untyped(&seen) && cell.readonly_kind().is_none() {
            let (container, _) = self.vivified_container("Any", next_positional)?;
            let _structure =
                crate::value::container_lock::ContainerStructGuard::acquire_for(None, &target);
            // Another thread may have given it one since: that one has stores.
            if untyped(&held.deref_container()) {
                Value::store_through_cell(&cell, &container.itemize_for_element_store());
            }
        }
        Ok(())
    }

    /// `%h<k>[0] = 8` where `%h<k>` holds the type object `held`: the entry
    /// takes the Array or Hash the next subscript needs. A typed hash is left
    /// to the store, which checks its value type.
    // Cost: O(1) expected, plus the construction of the new container.
    fn vivify_hash_entry(
        &mut self,
        target: &Value,
        key: &Value,
        held: &Value,
        next_positional: bool,
    ) -> Result<(), RuntimeError> {
        let ValueView::Hash(map) = target.view() else {
            return Ok(());
        };
        let type_name = match held.view() {
            ValueView::Package(name) => name.resolve(),
            ValueView::Nil => "Any".to_string(),
            _ => return Ok(()),
        };
        if map
            .value_type
            .as_deref()
            .is_some_and(|t| t != "Any" && t != "Mu")
            || target.is_immutable_map()
        {
            return Ok(());
        }
        if type_name == "Mu" {
            return Err(super::vm_typed_scalar_vivify::mu_subscript_refusal(
                next_positional,
                None,
            ));
        }
        if self.subscript_store_is_its_own(&type_name, next_positional) {
            return Ok(());
        }
        let (container, _) = self.vivified_container(&type_name, next_positional)?;
        let _structure =
            crate::value::container_lock::ContainerStructGuard::acquire_for(None, target);
        // SAFETY: aliased in-place mutation of a shared container; see
        // `gc_contents_mut`. No borrow into it is live across the write.
        let data = unsafe { crate::value::gc_contents_mut(&map) };
        let key = entry_key(&map, key);
        // Another thread may have given it one since: that one has stores.
        if data.map.get(&key).is_some_and(lacks_container) {
            data.map.insert(key, container.itemize_for_element_store());
        }
        Ok(())
    }

    /// `.AT-KEY(k)` / `.AT-POS(i)` on a missing element's DEFERRED vivification token
    /// (`SELF.AT-KEY('a').AT-KEY('b')` on an empty hash): Rakudo's
    /// `Any.AT-KEY` on an undefined container answers a container that
    /// vivifies the whole path on its first write, so the token is extended by
    /// one key step rather than read as `Any` (whose `AT-KEY` is a plain
    /// `Any`, losing the write: Rakudo::Slippy::Semilist's `%h{||@path} = v`,
    /// #21875). `None` for every other shape: an eager token or one whose
    /// entry holds a value now, a slice/junction key, and what is no position.
    /// In the cell of a variable bound to the element, the token stays the
    /// variable's: the new path starts at that cell.
    // Cost: O(p) in the token's path length p (the path is copied once).
    pub(crate) fn deferred_token_below(
        target: &Value,
        key: &Value,
        is_positional: bool,
    ) -> Option<Value> {
        let (token, cell) = match target.view() {
            ValueView::ContainerRef(cell) => (cell.load(), Some(cell.clone())),
            _ => (target.clone(), None),
        };
        let ValueView::HashEntryRef { root, path, eager } = token.view() else {
            return None;
        };
        if eager || !token.hash_entry_read().is_any_type_object() {
            return None;
        }
        if is_positional && positional_step(key, true).is_none() {
            return None;
        }
        if matches!(
            key.view(),
            ValueView::Array(..)
                | ValueView::Junction { .. }
                | ValueView::Seq(..)
                | ValueView::Slip(..)
                | ValueView::Range(..)
                | ValueView::RangeExcl(..)
                | ValueView::RangeExclStart(..)
                | ValueView::RangeExclBoth(..)
                | ValueView::GenericRange { .. }
                | ValueView::Whatever
                | ValueView::Sub(_)
        ) {
            return None;
        }
        let (root, mut extended_path) = match cell {
            Some(cell) => (crate::value::EntryRoot::Cell(cell), Vec::new()),
            None => (root.clone(), path.clone()),
        };
        extended_path.push(deferred_path_step(key, is_positional));
        Some(Value::hash_entry_ref(root, extended_path))
    }
}

/// The array index a subscript addresses, when it is positional (`[...]`)
/// *and* the index converts to one. A positional subscript whose index is
/// not a usable position (a negative, a `Whatever`, a slice, a
/// `WhateverCode`) has no array slot to name, so it falls back to the
/// associative treatment the path had before steps were typed rather than
/// inventing an index.
pub(crate) fn positional_step(index: &Value, is_positional: bool) -> Option<usize> {
    is_positional
        .then(|| crate::vm::vm_var_multidim_helpers::index_to_usize(index))
        .flatten()
}

/// The deferred-path step a subscript contributes.
pub(crate) fn deferred_path_step(index: &Value, is_positional: bool) -> crate::value::EntryStep {
    match positional_step(index, is_positional) {
        Some(i) => crate::value::EntryStep::Index(i),
        None => crate::value::EntryStep::Key(Value::hash_key_encode(index)),
    }
}

/// Whether `value` is no place for another subscript to store into: a type
/// object or `Nil`.
// Cost: O(1).
fn lacks_container(value: &Value) -> bool {
    matches!(value.view(), ValueView::Nil | ValueView::Package(_))
}

/// The ADR-0068 structure guard for a look into `root` or into a container
/// below it. Another thread's chained store resizes the levels below in place
/// under the ROOT's stripe, so a guard keyed on such a level excludes nothing
/// (#11538). No user code may run while it is held. `None` until a second
/// mutator thread exists.
// Cost: O(1).
pub(super) fn chain_read_guard(
    root: &Value,
) -> Option<crate::value::container_lock::ContainerStructGuard> {
    use crate::value::container_lock::ContainerStructGuard;
    match root.descalarize().view() {
        ValueView::ContainerRef(cell) => ContainerStructGuard::acquire_for_celled(&cell),
        _ => ContainerStructGuard::acquire_for(None, root),
    }
}

/// What another thread's guard over the row at `key` of `container` is keyed
/// on: the cell the row is bound to, if any, and the row's own node (a method
/// on the row, `%h<k>.shift`, knows the node alone). `None` when there is no
/// such row.
// Cost: O(1) expected.
pub(super) fn row_guard_keys(
    container: &Value,
    key: &str,
    is_positional: bool,
) -> Option<crate::value::container_lock::RowKeys> {
    use crate::value::container_lock::container_node_addr;
    let of = |row: &Value| match row.descalarize().view() {
        ValueView::ContainerRef(cell) => Some([
            Some(crate::gc::Gc::as_ptr(&cell) as usize),
            container_node_addr(cell.load().descalarize()),
        ]),
        _ => container_node_addr(row.descalarize()).map(|node| [Some(node), None]),
    };
    match container.descalarize().view() {
        ValueView::Array(items, _) if is_positional => key
            .parse::<usize>()
            .ok()
            .and_then(|i| items.get(i).and_then(of)),
        ValueView::Hash(map) if !is_positional => map.get(key).and_then(of),
        _ => None,
    }
}

/// Whether the element `key` of the variable value `root` has to get a
/// container of its own before a store below it
/// (`Interpreter::settle_deferred_element`, `Interpreter::vivify_element_cell`).
///
/// Another thread's store resizes the element in place under the root's
/// stripe, so this look holds that stripe, and it hands out no reference to
/// the element: one that outlived the look would make that store copy the
/// element, and lose its write.
// Cost: O(1) expected.
pub(super) fn element_wants_container(root: &Value, key: &Value, is_positional: bool) -> bool {
    let _structure = chain_read_guard(root);
    let target = root.deref_container();
    let wants = |held: &Value| match held.view() {
        ValueView::HashEntryRef { eager, .. } => !eager,
        ValueView::ContainerRef(cell) => {
            let inner = cell.load();
            lacks_container(&inner) || matches!(inner.view(), ValueView::HashEntryRef { .. })
        }
        _ => lacks_container(held),
    };
    match (
        target.descalarize().view(),
        positional_step(key, is_positional),
    ) {
        (ValueView::Array(items, _), Some(i)) => items.get(i).is_some_and(wants),
        (ValueView::Capture { positional, .. }, Some(i)) => positional.get(i).is_some_and(wants),
        (ValueView::Hash(map), None) => map.get(&entry_key(&map, key)).is_some_and(wants),
        _ => false,
    }
}

/// The key `map` files the element under that the subscript `key` names.
// Cost: O(k), k = length of the key's text.
fn entry_key(map: &crate::value::HashData, key: &Value) -> String {
    if map.key_type.is_some() {
        crate::runtime::utils::value_which_key(key)
    } else {
        Value::hash_key_encode(key)
    }
}
