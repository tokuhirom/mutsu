use super::vm_one_item_subscript::OneItemStore;
use super::vm_var_assign_hash_fast::PlainHashTarget;
use super::*;
use crate::value::ValueMap;

impl Interpreter {
    /// Track C: route a simple `%h{$k} = $v` through the shared cell when a
    /// thread is active, so concurrent `start` blocks accumulate into one hash
    /// instead of each mutating a private snapshot (last-writer-wins).
    /// Applies the same simplicity guards as `try_fast_hash_element_assign`
    /// (rejecting type constraints, defaults, bound indices, complex indices).
    /// Returns `Some(Ok)` when it wrote through the shared hash, else `None`.
    pub(crate) fn try_shared_hash_element_assign(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
    ) -> Option<Result<(), RuntimeError>> {
        // Cheap early-out: only meaningful while a thread shares this env.
        if !self.threads.shared_vars_active {
            return None;
        }
        if !self.local_bind_pairs.is_empty() {
            return None;
        }
        let var_name = crate::vm::vm_value_helpers::const_str(code, name_idx);
        if !var_name.starts_with('%') {
            return None;
        }
        // A routine's own `our %h` lives in the package mirror, which every read
        // resolves before the name-keyed lanes; the lane commit would write a
        // copy nothing reads back (#16221). The slow path writes the mirror.
        if self.our_package_container_key(var_name).is_some() {
            return None;
        }
        let stack_len = self.stack.len();
        if stack_len < 2 {
            return None;
        }
        let idx_ref = &self.stack[stack_len - 1];
        let val_ref = &self.stack[stack_len - 2];
        // Reject complex index types (slices/ranges/junctions need the full path).
        if matches!(
            idx_ref.view(),
            ValueView::Array(..)
                | ValueView::Junction { .. }
                | ValueView::GenericRange { .. }
                | ValueView::Range(..)
                | ValueView::RangeExcl(..)
                | ValueView::RangeExclStart(..)
                | ValueView::RangeExclBoth(..)
                | ValueView::Nil
                | ValueView::Seq(..)
                | ValueView::Slip(..)
        ) {
            return None;
        }
        // Reject bind-mode markers and Nil values (need default/type handling).
        if Self::is_bind_index_value(val_ref) || matches!(val_ref.view(), ValueView::Nil) {
            return None;
        }
        // Reject when type/key constraints, defaults, readonly, or bound indices
        // exist — those need the full assignment path's healing. ADR-0042
        // slice 1: the type/key-constraint check reads the target hash's own
        // embedded metadata (`container_type_metadata`, true iff `value_type`
        // OR `key_type` OR `declared_type` is set — a key-only object hash
        // like `my %h{Int}` has an empty `value_type`, so `element_constraint_for`
        // alone would miss it) instead of the scope-blind name-keyed map.
        // Scoped tightly: `current` must NOT stay alive past this check — it
        // holds a clone of the hash's Arc, and the fast-path commit below
        // (through `assign_hash_elem_to_shared_var`) needs to see this
        // variable's TRUE reference count, not one inflated by our own
        // temporary clone (see the `try_fast_hash_element_assign` comment
        // below, where this exact shape tripped its `strong_count > 2`
        // external-binding guard).
        {
            let current = self.env().get(var_name).cloned().unwrap_or(Value::NIL);
            if self.types.has_container_type_metadata(&current)
                || self.var_default(var_name).is_some()
                || self.lexicals.is_readonly(var_name)
            {
                return None;
            }
        }
        let var_name = var_name.to_string();
        let key = idx_ref.to_string_value();
        // Commit: pop idx then val and write through the shared cell.
        let idx = self.stack.pop().unwrap();
        let val = self.stack.pop().unwrap();
        // ADR-0040 slice 1: a real Hash element is a Scalar container, so an
        // aggregate stored into it itemizes (`%h{$k} = [1,2]` -> `$[1, 2]`).
        match loan_env!(
            self,
            assign_hash_elem_to_shared_var(
                &var_name,
                key,
                Self::itemize_value_for_element_store(val.clone())
            )
        ) {
            Some(_) => {
                self.stack.push(val);
                Some(Ok(()))
            }
            None => {
                // Not a shared hash after all (e.g. not yet seeded): restore the
                // [val, idx] stack order and fall through to the normal path.
                self.stack.push(val);
                self.stack.push(idx);
                None
            }
        }
    }

    /// Track C: route a simple `@a[$i] = $v` through the shared cell when a
    /// thread is active, so concurrent `start` blocks accumulate into one array
    /// instead of each mutating a private snapshot (last-writer-wins). Handles
    /// only the simple case: a plain non-negative integer index, a plain value,
    /// and no type constraints / defaults / shaped dims / bound indices. Returns
    /// `Some(Ok)` when it wrote through the shared array, else `None`.
    pub(crate) fn try_shared_array_element_assign(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
    ) -> Option<Result<(), RuntimeError>> {
        if !self.threads.shared_vars_active {
            return None;
        }
        if !self.local_bind_pairs.is_empty() {
            return None;
        }
        let var_name = crate::vm::vm_value_helpers::const_str(code, name_idx);
        if !var_name.starts_with('@') {
            return None;
        }
        // See `try_shared_hash_element_assign`: an `our @a` is read from the
        // package mirror, not the lane.
        if self.our_package_container_key(var_name).is_some() {
            return None;
        }
        let stack_len = self.stack.len();
        if stack_len < 2 {
            return None;
        }
        // Only a plain non-negative Int index; anything else (slice, Whatever,
        // negative, lazy) needs the full index-assign path.
        let idx = match self.stack[stack_len - 1].view() {
            ValueView::Int(n) if n >= 0 => n as usize,
            _ => return None,
        };
        let val_ref = &self.stack[stack_len - 2];
        if Self::is_bind_index_value(val_ref) || matches!(val_ref.view(), ValueView::Nil) {
            return None;
        }
        // Reject typed / defaulted / shaped / readonly / bound arrays — those need
        // the full path's native-fill, hole, and shape handling. ADR-0042
        // slice 1: the type-constraint check reads the target array's own
        // embedded metadata via `element_constraint_for` instead of the
        // scope-blind name-keyed map. Scoped tightly: `current` holds a clone
        // of the array's Arc and must not stay alive into the commit below,
        // which needs the variable's TRUE reference count (see the
        // `try_fast_hash_element_assign` comment for the bug this shape
        // caused when the clone lived too long).
        {
            let current = self.env().get(var_name).cloned().unwrap_or(Value::NIL);
            if self.element_constraint_for(var_name, &current).is_some()
                || self.var_default(var_name).is_some()
                || self.lexicals.is_readonly(var_name)
            {
                return None;
            }
        }
        let var_name = var_name.to_string();
        // Commit: pop idx then val and write through the shared cell.
        let idx_val = self.stack.pop().unwrap();
        let val = self.stack.pop().unwrap();
        // ADR-0040 slice 1: same itemize-at-store as the hash twin above.
        match loan_env!(
            self,
            assign_array_elem_to_shared_var(
                &var_name,
                idx,
                Self::itemize_value_for_element_store(val.clone())
            )
        ) {
            Some(_) => {
                self.stack.push(val);
                Some(Ok(()))
            }
            None => {
                // Not a shared array (e.g. not yet seeded): restore [val, idx]
                // stack order and fall through to the normal path.
                self.stack.push(val);
                self.stack.push(idx_val);
                None
            }
        }
    }

    /// Fast path for simple hash element assignment: `%h{$key} = $val`.
    ///
    /// Returns `Some(Ok(()))` if the fast path handled the assignment,
    /// `None` if the caller should fall through to the full slow path.
    /// The fast path never returns `Some(Err(...))` — any edge case that
    /// might error falls through to the slow path instead.
    ///
    /// Preconditions checked (all must hold for the fast path to fire):
    /// - Variable name starts with `%` (hash sigil)
    /// - Stack top two values are a simple index (not Array/Junction/GenericRange/Nil)
    ///   and a simple value (not a bind-mode marker)
    /// - The variable exists in the env as a plain `Hash` value
    /// - No type constraints, no key constraints, no var defaults
    /// - Variable is not readonly (not bound via `:=`)
    /// - No container type metadata on the hash
    pub(crate) fn try_fast_hash_element_assign(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
        _is_positional: bool,
        target_slot: Option<u32>,
    ) -> Option<Result<(), RuntimeError>> {
        let var_name = crate::vm::vm_value_helpers::const_str(code, name_idx);
        // Only handle %-sigiled hash variables
        if !var_name.starts_with('%') {
            return None;
        }
        // A module routine's own `our %h` lives in the package mirror, which
        // every read resolves before env; the commit below writes env, so it
        // would store into the loading scope's binding and lose the key
        // (Ake's `%TASKS{$name} = ...`). The slow path writes through the
        // mirror (`env_root_descended_mut_tracked`). Same guard as the early
        // lane's `fast_hash_lane_root_is_env`.
        if self.our_package_container_key(var_name).is_some() {
            return None;
        }
        // Resolved once through the chunk's memoized constant-symbol table and
        // threaded through every env probe below (`get_sym`/`get_mut_sym`/
        // `is_readonly_sym`). This path re-interned `var_name` at each of them
        // -- a thread-local `RefCell` borrow plus a string hash per probe, four
        // per store, for a name the compiler already knew.
        let var_sym = code.const_sym(name_idx);
        // Peek at stack to check for bind-mode marker and complex indices
        // without popping (we'll pop only if we commit to the fast path)
        let stack_len = self.stack.len();
        if stack_len < 2 {
            return None;
        }
        // idx is on top of stack, val is below it
        let idx_ref = &self.stack[stack_len - 1];
        let val_ref = &self.stack[stack_len - 2];
        // Reject complex index types that need special handling
        if matches!(
            idx_ref.view(),
            ValueView::Array(..)
                | ValueView::Junction { .. }
                | ValueView::GenericRange { .. }
                | ValueView::Range(..)
                | ValueView::RangeExcl(..)
                | ValueView::RangeExclStart(..)
                | ValueView::RangeExclBoth(..)
                | ValueView::Nil
                | ValueView::Seq(..)
                | ValueView::Slip(..)
                // A bare type object key coerces to "" with a string-context
                // warning (or dispatches a user .Str) — handled on the slow path.
                | ValueView::Package(..)
        ) {
            return None;
        }
        // Reject bind-mode marker values
        if Self::is_bind_index_value(val_ref) {
            return None;
        }
        // Reject Nil values (need default/type-object handling)
        if matches!(val_ref.view(), ValueView::Nil) {
            return None;
        }
        // The key the commit below stores under, stringified ONCE here and
        // moved into the insert -- `%h{$k} = $v` used to build the same
        // `String` twice per store.
        let key = self.stack[stack_len - 1].to_string_value();
        let target = self.plain_hash_lane_target(code, name_idx, target_slot)?;
        let env = self.env();
        match (target, env.get_sym(var_sym).map(Value::view)) {
            (PlainHashTarget::Hash { local_slot }, Some(ValueView::Hash(hash_arc))) => {
                // Peek at the existing element: a bound ref takes the slow path.
                if let Some(existing) = hash_arc.get(&key) {
                    let is_bound = match existing.view() {
                        ValueView::HashEntryRef { .. } | ValueView::Scalar(..) => true,
                        // Slice 2b: a `=`-shared (or `:=`-bound) element holds a
                        // `ContainerRef` cell; reassignment needs the slow path's
                        // replace-vs-write-through guard, not a blind insert.
                        ValueView::ContainerRef(_) => true,
                        // ADR-0040 §9 seen from the DESTINATION side: an element
                        // can BE a `Proxy` (`%h<k> := Proxy.new(...)`), and it
                        // mediates its own store -- a blind insert would replace
                        // the container instead of firing its `STORE`. The
                        // preamble's `existing_element_container` probe used to
                        // catch this before the lane was ever reached; the lane
                        // is consulted first now, so it has to ask itself. A
                        // `VarRef` back-reference is the same kind of mediating
                        // slot and is refused with it.
                        ValueView::Proxy { .. } | ValueView::VarRef { .. } => true,
                        ValueView::Pair(name, _) if name.starts_with("__mutsu_bound") => true,
                        _ => false,
                    };
                    if is_bound {
                        return None;
                    }
                }
                // All checks passed — commit to fast path
                self.stack.pop();
                let val = self.stack.pop().unwrap();
                // `key` is moved into the insert below; `%*ENV<HOME>` is the
                // one store that needs to know it afterwards.
                let stores_env_home = var_name == "%*ENV" && key == "HOME";
                // ADR-0040 slice 1: itemize the stored value, not the rvalue
                // pushed below (that push is a pre-existing, separate
                // scalar-context-itemization concern).
                self.commit_plain_hash_insert(
                    code,
                    name_idx,
                    target_slot,
                    local_slot,
                    key,
                    Self::itemize_value_for_element_store(val.clone()),
                );
                // `%*ENV` is an ordinary hash, as in rakudo: a write is never
                // mirrored into the C-level process environment (#11241);
                // children see it because `run`/`shell`/`Proc::Async` pass the
                // hash as their environment. Only `$*HOME` follows
                // `%*ENV<HOME>`.
                if stores_env_home {
                    let home_str = val.to_string_value();
                    let home_val = self.make_io_path_instance(&home_str);
                    self.env_mut()
                        .insert("$*HOME".to_string(), home_val.clone());
                    self.env_mut().insert("*HOME".to_string(), home_val);
                }
                // A single hash-key assignment names one scalar slot, so the
                // rvalue is itemized (`@z = (%h<x> = 1, 2)` => `@z.elems == 1`).
                // The fast path only handles a single scalar key (complex indices
                // are rejected above), so this is always a single-element result.
                self.stack.push(Self::itemize_value(val));
                Some(Ok(()))
            }
            (PlainHashTarget::Absent, None) => {
                // Hash doesn't exist yet — auto-vivify and insert
                let idx = self.stack.pop().unwrap();
                let val = self.stack.pop().unwrap();
                let key = idx.to_string_value();
                let mut map = ValueMap::default();
                // ADR-0040 slice 1: itemize the stored value.
                map.insert(key.clone(), Self::itemize_value(val.clone()));
                self.env_mut()
                    .insert(var_name.to_string(), Value::hash(map));
                // `%*ENV` is never mirrored into the process environment
                // (#11241); only `$*HOME` follows `%*ENV<HOME>`.
                if var_name == "%*ENV" && key == "HOME" {
                    let home_str = val.to_string_value();
                    let home_val = self.make_io_path_instance(&home_str);
                    self.env_mut()
                        .insert("$*HOME".to_string(), home_val.clone());
                    self.env_mut().insert("*HOME".to_string(), home_val);
                }
                self.stack.push(Self::itemize_value(val));
                Some(Ok(()))
            }
            _ => None, // Not a Hash — fall through to slow path
        }
    }

    /// A positional element store into a `Seq`, which rakudo decides per
    /// ELEMENT — a `Seq` is not an assignable container of its own.
    ///
    /// An element-producing `Seq` (`@a.values`, `@a.kv`, `@a.pairs`) keeps the
    /// producer's element cells alive, so the assignment writes THROUGH the
    /// cell to the source container. Every other element is a plain value with
    /// no slot to replace, and the store is refused naming that element:
    /// `my $s = (1, 2, 3).Seq; $s[0] = 5` is "Cannot modify an immutable Int
    /// (1)", while `my $x = 1; my $s = ($x, 2).Seq; $s[0] = 5` sets `$x` — the
    /// same element-keyed rule the immutable `List` store already applies.
    /// Neither the named nor the generic element-assign machinery knows how to
    /// store into a `Seq`, so without this the write is silently discarded.
    ///
    /// Returns `None` when the target is not a `Seq` this can decide on (the
    /// caller falls through to its ordinary paths), otherwise the outcome of
    /// the store.
    ///
    /// Shared by [`Self::exec_index_assign_generic_op`] (the computed-target
    /// spelling, `(@a.values)[0] = "x"`) and the named-receiver one
    /// (`my \s = @a.values; s[0] = "x"`), which used to differ: the same Seq
    /// reached through a variable dropped the write.
    pub(crate) fn try_seq_element_cell_assign(
        &mut self,
        target: &Value,
        idx: &Value,
        val: &Value,
        is_positional: bool,
    ) -> Option<Result<(), RuntimeError>> {
        if !is_positional {
            return None;
        }
        // A not-yet-run `.map`/`.grep` body (`SeqSource::MapGrep`) has to run
        // its callback before the store can be decided: the refusal names the
        // ELEMENT it addressed ("Cannot modify an immutable Int (2)"), and an
        // unpulled body presents ADR-0034's empty seed, which named `Nil`
        // instead (`t/producer-seq-named-receiver-write.t`). Unlike the
        // genuinely one-shot sources below, a `MapGrep` source is finite and
        // stays re-readable after the pull.
        if let Err(e) = self.reify_map_grep_seq(target) {
            return Some(Err(e));
        }
        let ValueView::Seq(body) = target.view() else {
            return None;
        };
        // A body that still has a producer to pull from is left alone: forcing
        // it merely to refuse the store would consume a one-shot iterator (and
        // could run forever on an unbounded one). Only an already-materialized
        // sequence is decided here.
        if !body.has_element_containers() && body.has_deferred_source() {
            return None;
        }
        // A plain gather is decided per element through its coroutine list
        // (`try_lazylist_element_cell_assign`), pulled only to the index.
        if body.is_gather_source() {
            return None;
        }
        let indices: Vec<usize> = match idx.view() {
            ValueView::Array(items, kind) if !kind.is_itemized() => items
                .iter()
                .filter_map(crate::vm::vm_var_multidim_helpers::index_to_usize)
                .collect(),
            ValueView::Range(..)
            | ValueView::RangeExcl(..)
            | ValueView::RangeExclStart(..)
            | ValueView::RangeExclBoth(..)
            | ValueView::GenericRange { .. } => {
                let expanded = match self.assignment_rhs_values(idx) {
                    Ok(v) => v,
                    Err(e) => return Some(Err(e)),
                };
                expanded
                    .iter()
                    .filter_map(crate::vm::vm_var_multidim_helpers::index_to_usize)
                    .collect()
            }
            _ => crate::vm::vm_var_multidim_helpers::index_to_usize(idx)
                .into_iter()
                .collect(),
        };
        // One element takes the value whole; a slice deals out its items.
        let whole = !crate::vm::vm_hyper_method_ops::hyper_subscript_index_is_slice(idx);
        let values = if whole {
            vec![val.clone().into_deref()]
        } else {
            match self.assignment_rhs_values(val) {
                Ok(v) => v,
                Err(e) => return Some(Err(e)),
            }
        };
        for (value_index, element_index) in indices.iter().copied().enumerate() {
            // Past the end there is nothing at all to write: rakudo's `AT-POS`
            // hands back `Nil` and refuses the store on it ("Cannot modify an
            // immutable Nil value").
            let Some(slot) = body.get(element_index).cloned() else {
                return Some(Err(RuntimeError::assignment_ro_value(Value::NIL)));
            };
            let assigned = values.get(value_index).cloned().unwrap_or(Value::NIL);
            // A Proxy or deferred hash entry owns its store, even inside a cell.
            if slot.with_deref(|v| v.is_proxy_value() || v.is_hash_entry_ref_value())
                && let Some(stored) = self.assign_lvalue_container(&slot, assigned.clone())
            {
                match stored {
                    Ok(_) => continue,
                    Err(e) => return Some(Err(e)),
                }
            }
            let ValueView::ContainerRef(cell) = slot.view() else {
                // An Array or a Hash is a container itself, and a List hands
                // its items to the containers it holds. Only the elements of a
                // Seq are stored into that way: `.List`, `.list` and `.cache`
                // answer a List, whose elements are values.
                let held = slot.deref_container().into_descalarized();
                let is_list = matches!(
                    body.view(),
                    crate::value::SeqView::List | crate::value::SeqView::ItemList
                );
                if !is_list && matches!(held.view(), ValueView::Array(..) | ValueView::Hash(_)) {
                    match self.store_into_returned_aggregate(&held, assigned) {
                        Ok(Some(_)) => continue,
                        Ok(None) => {}
                        Err(e) => return Some(Err(e)),
                    }
                }
                return Some(Err(
                    RuntimeError::assignment_ro_value(held.clone()).refusing(held)
                ));
            };
            let assigned = match self.coerce_container_cell_store(&cell, assigned) {
                Ok(assigned) => assigned,
                Err(e) => return Some(Err(e)),
            };
            cell.store(if whole {
                assigned.itemize_for_element_store()
            } else {
                assigned
            });
        }
        Some(Ok(()))
    }

    /// The `LazyList` twin of [`Self::try_seq_element_cell_assign`]: a
    /// positional element store into a BARE `LazyList` (a `gather`, lazy
    /// pipe, sequence, ... held by a `$`/list-context variable; an `@` array
    /// is an `Array` with a lazy tail, ADR-19760) is decided per ELEMENT, the
    /// same as a `Seq`. Without it, the generic named-element-assign tail
    /// (`exec_index_assign_expr_named_op_inner`) has no arm for
    /// `ValueView::LazyList` at all, and its final autovivify fallback
    /// silently REPLACES the whole `LazyList` with a fresh one-element Array
    /// — `my $s = gather { take 1; take 2 }; $s[0] = 5; say $s` printed
    /// `[5]`, truncating element 2, where rakudo refuses the store naming the
    /// touched element ("Cannot modify an immutable Int (1)").
    ///
    /// A bare `LazyList`'s elements are plain values by construction — the
    /// force path never itemizes them — so ordinarily
    /// every element is refused. The `ContainerRef` check below is what lets
    /// a `take-rw`-produced element (which can stash a real cell) write
    /// through instead, mirroring the Seq producer-cell rule exactly.
    ///
    /// Returns `None` when the target is not a bare `LazyList`, or the index
    /// is not a single positional element (the caller falls through to its
    /// ordinary paths); otherwise the outcome of the store.
    pub(crate) fn try_lazylist_element_cell_assign(
        &mut self,
        target: &Value,
        idx: &Value,
        val: &Value,
        is_positional: bool,
    ) -> Result<Option<Result<(), RuntimeError>>, RuntimeError> {
        if !is_positional {
            return Ok(None);
        }
        // A plain gather `Seq` stores through its inner coroutine list, whose
        // cache is what the Seq's own reads return (ADR-11678).
        let list = match target.view() {
            ValueView::Seq(body) => match body.gather_source() {
                Some(list) => list,
                None => return Ok(None),
            },
            _ => target.clone(),
        };
        let ValueView::LazyList(ll) = list.view() else {
            return Ok(None);
        };
        // `@a.lazy[0, 1] = 5, 6`: each index takes its own value. Only a list
        // of indices is known to end.
        if let ValueView::Array(indices, kind) = idx.view()
            && !kind.is_itemized()
        {
            let mut values = self.assignment_rhs_values(val)?.into_iter();
            for index in indices.iter() {
                let value = values.next().unwrap_or(Value::NIL);
                match self.try_lazylist_element_cell_assign(&list, index, &value, true)? {
                    Some(Ok(())) => {}
                    other => return Ok(other),
                }
            }
            return Ok(Some(Ok(())));
        }
        let Some(index) = crate::vm::vm_var_multidim_helpers::index_to_usize(idx) else {
            return Ok(None);
        };
        // Bounded to the touched index, matching raku (and mirroring
        // `reify_array_for_index`): reifies only as far as this element, so
        // an infinite source stays live rather than hanging or being forced
        // in full.
        let items = self.force_lazy_list_vm_n(&ll, index + 1)?;
        let Some(slot) = items.get(index).cloned() else {
            // Past the end: rakudo's `AT-POS` hands back `Nil` and refuses
            // the store on it, same as the Seq twin above.
            return Ok(Some(Err(RuntimeError::assignment_ro_value(Value::NIL))));
        };
        // `Nil` puts the container's default there.
        if (val.is_nil() && slot.is_container_ref()
            || slot.with_deref(|v| v.is_proxy_value() || v.is_hash_entry_ref_value()))
            && let Some(stored) = self.assign_lvalue_container(&slot, val.clone())
        {
            return Ok(Some(stored.map(|_| ())));
        }
        match slot.view() {
            ValueView::ContainerRef(cell) => {
                let val = match self.coerce_container_cell_store(&cell, val.clone()) {
                    Ok(val) => val,
                    Err(e) => return Ok(Some(Err(e))),
                };
                *cell.lock().unwrap_or_else(|e| e.into_inner()) = val;
                Ok(Some(Ok(())))
            }
            // A plain `take` of an itemized value (`take $(1)`, `take $(1,2,3)`,
            // `take $[1,2]`) leaves a readonly item in the gathered slot: rakudo
            // refuses the store as a readonly variable (X::AdHoc), not as an
            // immutable value (#22281). A `take-rw` of a variable arrives as a
            // `ContainerRef` (the arm above) and stays writable.
            ValueView::Scalar(_) => Ok(Some(Err(RuntimeError::readonly_variable()))),
            ValueView::Array(_, kind) if kind.is_itemized() => {
                Ok(Some(Err(RuntimeError::readonly_variable())))
            }
            ValueView::Hash(_) if slot.hash_is_itemized() => {
                Ok(Some(Err(RuntimeError::readonly_variable())))
            }
            _ => {
                let held = slot.deref_container();
                Ok(Some(Err(
                    RuntimeError::assignment_ro_value(held.clone()).refusing(held)
                )))
            }
        }
    }

    /// A chained subscript can reach a sequence as its final receiver.
    /// Dispatch the store after releasing the root's structure guard, since
    /// pulling the addressed element can run code.
    pub(super) fn try_chained_sequence_store(
        &mut self,
        row: &Value,
        idx: &Value,
        value: &Value,
        positional: bool,
    ) -> Result<bool, RuntimeError> {
        let row = row.deref_container();
        let target = row.descalarize();
        if !matches!(target.view(), ValueView::Seq(_) | ValueView::LazyList(_)) {
            return Ok(false);
        }
        if let Some(error) = self.scalar_subscript_protocol_error(target, positional) {
            return Err(error);
        }
        if let Some(result) = self.try_seq_element_cell_assign(target, idx, value, positional) {
            return result.map(|()| true);
        }
        if let Some(result) =
            self.try_lazylist_element_cell_assign(target, idx, value, positional)?
        {
            return result.map(|()| true);
        }
        Ok(false)
    }

    // Cost: O(1) for a single in-range or autovivifying `Int` index on a plain array
    // (growing past the end is O(g) amortized, g = new slots); O(k) for a slice
    // assignment, k = indices. Shaped targets pay `assign_array_multidim`'s O(E).
    pub(super) fn exec_index_assign_expr_named_op(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
        is_positional: bool,
        target_slot: Option<u32>,
        element_share: bool,
    ) -> Result<(), RuntimeError> {
        self.store_with_held_key(
            code,
            name_idx,
            is_positional,
            target_slot,
            element_share,
            None,
        )
    }

    // Cost: as exec_index_assign_expr_named_op, plus O(1) to retain the converted key.
    pub(super) fn store_with_held_key(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
        is_positional: bool,
        target_slot: Option<u32>,
        element_share: bool,
        held_key: Option<u32>,
    ) -> Result<(), RuntimeError> {
        // A package-block `my %h` reached from one of the package's routines
        // lives in the package store. That is a Named place, so the wrapper
        // supplies it to the by-name paths. A routine's own declared `my %h` is
        // a Slot place and needs no temporary env binding.
        // Everything below finds the container by name in the env, the lane of
        // shared arrays and the struct guard too.
        self.with_own_lexical_seeded(code, (name_idx, target_slot), |vm| {
            vm.store_with_held_key_seeded(
                code,
                name_idx,
                is_positional,
                target_slot,
                element_share,
                held_key,
            )
        })
    }

    // Cost: as `store_with_held_key`.
    fn store_with_held_key_seeded(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
        is_positional: bool,
        target_slot: Option<u32>,
        element_share: bool,
        held_key: Option<u32>,
    ) -> Result<(), RuntimeError> {
        // A store past the reified prefix of a lazy-tailed array reifies up to
        // it first, so it lands on the element the tail would have produced
        // (ADR-19760).
        if is_positional {
            self.reify_named_root_for_store(code, name_idx, target_slot)?;
        }
        // ADR-18752: an in-range store of a plain word into a celled array
        // that several threads share takes the stripes on the shared side.
        if is_positional
            && !element_share
            && self.try_shared_in_range_store(code, name_idx, target_slot)
        {
            return Ok(());
        }
        // ADR-0068: the element read (`existing_element_container`) and the
        // store below walk and restructure a container that other threads
        // sharing the variable reach (`%!h{$k} = 1` in a method), so a second
        // thread's insert/rehash is a use after free (#12491). Same keying as
        // the `++` and `:delete` routes; a no-op until a second VM mutator
        // thread exists. The rvalue is already evaluated; only a `Proxy` STORE
        // reached from here can run user code under the guard.
        let _struct_guard = self.named_root_struct_guard(
            code,
            target_slot,
            crate::vm::vm_value_helpers::const_str(code, name_idx),
        );
        // `%*ENV<K> = v` in a sub lands in the frame overlay's copy of the
        // base-tier hash and would die with the frame; publish it to the
        // process stash, as a whole `%*ENV = ...` is (#16559).
        let process_env =
            self.process_hash_store_begin(crate::vm::vm_value_helpers::const_str(code, name_idx));
        let result = self.exec_index_assign_expr_named_op_unseeded(
            code,
            name_idx,
            is_positional,
            target_slot,
            element_share,
            held_key,
        );
        if process_env && result.is_ok() {
            self.publish_process_hash_store();
        }
        result
    }

    /// Whether the variable named by constant `name_idx` (local `slot` when
    /// known) holds an Array/Hash node `does` composed roles onto (#21224).
    // Cost: O(1): one slot or env read and a null check.
    fn named_target_is_composed(
        &self,
        code: &CompiledCode,
        name_idx: u32,
        slot: Option<u32>,
    ) -> bool {
        let composed = |v: &Value| {
            v.with_deref(|v| match v.view() {
                ValueView::Hash(node) => node.composition.is_composed(),
                ValueView::Array(node, _) => node.composition.is_composed(),
                _ => false,
            })
        };
        match slot.and_then(|slot| self.locals.get(slot as usize)) {
            Some(v) => composed(v),
            None => self
                .env()
                .get_sym(code.const_sym(name_idx))
                .is_some_and(composed),
        }
    }

    fn exec_index_assign_expr_named_op_unseeded(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
        is_positional: bool,
        target_slot: Option<u32>,
        element_share: bool,
        held_key: Option<u32>,
    ) -> Result<(), RuntimeError> {
        // The subscript is a value: a `Proxy` key (`%h{$p} = v`) addresses
        // the element its FETCH answers, as the read side already does.
        self.fetch_proxy_on_top()?;
        let whole = !is_positional
            || self.stack.len() >= 2
                && Self::is_bind_index_value(&self.stack[self.stack.len() - 2]);
        let own_lane = is_positional
            && super::vm_value_helpers::const_str(code, name_idx).starts_with('@')
            && self.binds_through_lazy_lists(|vm| vm.store_root(code, name_idx, target_slot));
        if own_lane {
            self.reify_for_lazy_bind(&self.store_root(code, name_idx, target_slot))?;
        } else if self.lazy_index_on_top(|vm| vm.store_root(code, name_idx, target_slot), whole)? {
            self.finish_store_of_nothing(2);
            return Ok(());
        }
        self.seq_subscript_on_top()?;
        if self.stack.len() >= 2
            && Self::is_bind_index_value(&self.stack[self.stack.len() - 2])
            && let Some(refusal) = target_slot
                .and_then(|slot| self.locals.get(slot as usize))
                .or_else(|| self.env().get_sym(code.const_sym(name_idx)))
                .and_then(|root| Self::element_bind_refusal(&root.deref_container(), is_positional))
        {
            return Err(refusal);
        }
        // A user `postcircumfix` candidate decides which element is addressed.
        self.remap_index_through_user_postcircumfix(code, name_idx, is_positional, target_slot)?;
        // A `Failure` key is coerced with `.Str` by `postcircumfix:<{ }>`,
        // which throws an unhandled one before anything is stored (#21295),
        // as the read side does (`failure_subscript`).
        if is_positional {
            self.positional_store_index_on_top(Some(crate::vm::vm_value_helpers::const_str(
                code, name_idx,
            )))?;
            if self.stack.last().is_some_and(Value::is_array_view_value)
                && let Some(target) = target_slot
                    .and_then(|slot| self.locals.get(slot as usize).cloned())
                    .or_else(|| self.env().get_sym(code.const_sym(name_idx)).cloned())
            {
                self.endless_ranges_on_top(&target);
            }
        } else {
            self.failure_key_on_top()?;
            self.range_keys_on_top();
        }
        // A user object key of a `Str`-keyed hash is stored under its `.Str`
        // (#13293), the key the read side looks up.
        if !is_positional
            && let Some(last) = self.stack.last()
            && Self::index_may_run_str(last)
            && let Some(hash) = target_slot
                .and_then(|slot| self.locals.get(slot as usize).cloned())
                .or_else(|| self.env().get_sym(code.const_sym(name_idx)).cloned())
        {
            let key = self.stack.pop().unwrap_or(Value::NIL);
            let key = self.key_to_store(&hash, key)?;
            if let Some(slot) = held_key
                && matches!(key.view(), ValueView::Str(_))
            {
                self.locals[slot as usize] = key.clone();
            }
            self.stack.push(key);
        }
        // `self[...] = ...` in a role method names the implicit invocant, not
        // an ordinary lexical aggregate.  Handle a role-mixed aggregate before
        // the name-keyed fast lanes: those lanes quite correctly only recognize
        // `@`/`%` names, while their generic fallback would autovivify a Hash
        // under the name `self` and discard the Mixin wrapper.
        if crate::vm::vm_value_helpers::const_str(code, name_idx) == "self"
            && self.stack.len() >= 2
            && let Some(target) = target_slot
                .and_then(|slot| self.locals.get(slot as usize).cloned())
                .or_else(|| self.env().get_sym(code.const_sym(name_idx)).cloned())
                .map(|value| value.deref_container())
            && matches!(target.view(), ValueView::Mixin(..))
        {
            let mut idx = self
                .stack
                .last()
                .cloned()
                .unwrap_or(Value::NIL)
                .deref_container()
                .deitemize_for_sigil_bind();
            while let ValueView::Mixin(inner, _) = idx.view() {
                let inner = inner.as_ref().clone();
                if !matches!(
                    inner.view(),
                    ValueView::Array(..) | ValueView::Seq(..) | ValueView::Slip(_)
                ) {
                    break;
                }
                idx = inner;
            }
            let val = self.stack[self.stack.len() - 2].clone();
            let range_indices = crate::vm::vm_var_assign_typed::slice_indices_from_index(&idx)
                .or_else(|| match idx.view() {
                    ValueView::Array(items, ..) => items
                        .iter()
                        .map(crate::vm::vm_var_multidim_helpers::index_to_usize)
                        .collect::<Option<Vec<_>>>(),
                    ValueView::Seq(items) => items
                        .iter()
                        .map(crate::vm::vm_var_multidim_helpers::index_to_usize)
                        .collect::<Option<Vec<_>>>(),
                    ValueView::Slip(items) => items
                        .iter()
                        .map(crate::vm::vm_var_multidim_helpers::index_to_usize)
                        .collect::<Option<Vec<_>>>(),
                    _ => None,
                });
            let range_slice = if let Some(indices) = range_indices {
                Some((indices, self.assignment_rhs_values(&val)?))
            } else {
                None
            };
            if self
                .assign_role_mixin_element(&target, &idx, &val, &range_slice)?
                .is_some()
            {
                self.stack.pop();
                self.stack.pop();
                self.stack.push(val);
                return Ok(());
            }
        }
        // #8069 §4.1: a plain `@a[$i] = $v` is a `Vec` slot write, and every
        // probe below asks about a shape that store has already been refused
        // for. Consulted FIRST so the common store pays none of them; it
        // touches nothing unless it commits, so a decline leaves the rest of
        // this function running exactly as it did before.
        // An `=`-element share is recorded by the full path below, which the
        // early lanes skip, so they are not consulted for one.
        // Nor is a node `does` composed roles onto: its roles' `ASSIGN-KEY` /
        // `AT-KEY` are the full path's (#21224).
        let early_lanes =
            !element_share && !self.named_target_is_composed(code, name_idx, target_slot);
        if early_lanes
            && let Some(result) =
                self.try_fast_array_element_assign_early(code, name_idx, is_positional, target_slot)
        {
            return result;
        }
        // The Associative twin of the lane above, consulted at the same point
        // and for the same reason: every probe below asks about a shape a plain
        // `%h{$k} = $v` has already been refused for. It was the LAST thing this
        // dispatch chain tried until now, which is why the hash store cost 3,642
        // instructions against the array store's 1,115 (#8069).
        if early_lanes
            && let Some(result) =
                self.try_fast_hash_element_assign_early(code, name_idx, is_positional, target_slot)
        {
            return result;
        }
        // The same store into a hash this frame reaches through a captured
        // cell (`vm_var_assign_hash_cell.rs`, #18055).
        if early_lanes
            && let Some(result) = self.try_fast_captured_hash_element_assign(
                code,
                name_idx,
                is_positional,
                target_slot,
            )
        {
            return result;
        }
        // ... and into such an array (`vm_var_assign_array_cell.rs`, #16874).
        if early_lanes
            && let Some(result) = self.try_fast_captured_array_element_assign(
                code,
                name_idx,
                is_positional,
                target_slot,
            )
        {
            return result;
        }
        // The `$`-held twin of the array lane above: `$d[$i] = $v` and
        // `$d[$i] := ...` on an Array living in the scalar's own slot (#17429).
        if early_lanes
            && let Some(result) =
                self.try_fast_slot_array_element_store(code, name_idx, is_positional, target_slot)
        {
            return result;
        }
        // The VM local slot is authoritative for a lexical scalar between env
        // synchronization points.  A Range receiver is immutable even when the
        // scalar wrapper came from ordinary `my $r = ...` assignment.
        //
        // Only for a POSITIONAL subscript. A Range does `Positional`, so
        // `$r[0] = 5` reaches the store and is refused as immutable; it does
        // NOT do `Associative`, so `$r<k> = 5` never gets that far and rakudo
        // answers the protocol error instead ("Type Range does not support
        // associative indexing.") -- see `scalar_subscript_protocol_error`.
        if is_positional
            && let Some(value) = target_slot
                .and_then(|slot| self.locals.get(slot as usize))
                .map(|value| value.deref_container().descalarize().clone())
                .filter(|value| value.is_range())
        {
            return Err(self.range_element_store_refusal(value));
        }
        // A positional subscript write on an `is Map` instance (`%vm[0] = 42`,
        // a ValueMap) reaches `Any.ASSIGN-POS`, which stores through the Map and
        // is refused as immutable; it must not turn the instance into a Hash.
        if is_positional
            && let Some(value) = target_slot
                .and_then(|slot| self.locals.get(slot as usize).cloned())
                .or_else(|| self.env().get_sym(code.const_sym(name_idx)).cloned())
                .map(|value| value.deref_container().descalarize().clone())
            && is_map_subclass_instance(&value)
        {
            return Err(RuntimeError::assignment_ro_value(value));
        }
        // A positional write on a plain Hash (`%h[0] = 42`): a Hash does not do
        // `Positional`, so this is the inherited `Any.ASSIGN-POS`/`BIND-POS`.
        // Index 0 is the hash itself (`STORE`, so an odd list dies with
        // `X::Hash::Store::OddNumber`); any other index is `X::OutOfRange`;
        // a bind is `X::Bind`.
        if is_positional
            && self.stack.len() >= 2
            && !matches!(
                self.stack[self.stack.len() - 1].view(),
                ValueView::Str(_) | ValueView::Package(_)
            )
            && let Some(target) = target_slot
                .and_then(|slot| self.locals.get(slot as usize).cloned())
                .or_else(|| self.env().get_sym(code.const_sym(name_idx)).cloned())
                .map(|value| value.deref_container().descalarize().clone())
            && let ValueView::Hash(gc) = target.view()
            && gc.declared_type.as_deref() != Some("Map")
            // A scalar variable that holds the Hash is itself index 0's
            // container (`scalar_subscript_protocol_error`'s caller).
            && self.names_a_hash_variable(code, name_idx)
        {
            let mut rhs = self.stack[self.stack.len() - 2].clone();
            if Self::is_bind_index_value(&rhs) {
                if !element_share {
                    return Err(RuntimeError::bind("Hash"));
                }
                // `%h[0] = %g` is an assignment, whose store shares `%g`.
                rhs = Self::unwrap_bind_index_value(rhs).0.into_deref();
            }
            let index = self.stack[self.stack.len() - 1].clone();
            self.stack.truncate(self.stack.len() - 2);
            match self.one_item_store_target(&target, &index)? {
                OneItemStore::Item => {}
                OneItemStore::Slice(0) => {
                    self.stack
                        .push(crate::vm::vm_one_item_subscript::empty_slice_value());
                    return Ok(());
                }
                // The slice holds the hash itself, which is no container.
                OneItemStore::Slice(_) | OneItemStore::Pairs => {
                    return Err(RuntimeError::new("Cannot assign to an immutable value"));
                }
            }
            let rhs = rhs.deref_container();
            self.store_into_hash(&gc, &rhs)?;
            self.stack.push(rhs);
            return Ok(());
        }
        let var_sym = code.const_sym(name_idx);
        if let Some(value) = self
            .env()
            .get_sym(var_sym)
            .map(|value| value.deref_container().descalarize().clone())
            .filter(|value| value.is_range())
        {
            if !is_positional {
                return Err(RuntimeError::new(format!(
                    "Type {} does not support associative indexing.",
                    crate::runtime::utils::value_type_name(&value)
                )));
            }
            return Err(self.range_element_store_refusal(value));
        }
        // `%h{*} = ...` is refused: an associative slice has no order to assign
        // across. rakudo answers `X::AdHoc` with this exact message, and the
        // refusal does not depend on the hash being empty. Without it the
        // `Whatever` fell through to the ordinary key path and was STRINGIFIED
        // into a literal `"*"` key -- a silent write that nothing detects.
        //
        // Deliberately narrow: a READ (`%h{*}`, which lists the values) is
        // unaffected, and so is the POSITIONAL `@a[*] = 7, 8, 9`, which rakudo
        // does allow because an array's order is well-defined.
        if !is_positional
            && matches!(
                self.stack.last().map(Value::view),
                Some(ValueView::Whatever)
            )
        {
            return Err(super::vm_plain_value_element_store::every_key_store_error());
        }

        // A variable still holding a DEFERRED vivification token has no
        // container to assign into yet (`my $x := %h<g>; $x[0] = 'x'`); every
        // helper below resolves the token to `Any` and drops the write. Handle
        // it first: walk-create the path and promote the binding to a cell.
        if let Some(result) =
            self.try_deferred_token_index_assign(code, name_idx, target_slot, &[is_positional])
        {
            return result;
        }
        // ADR-0039 slice 1: `name_idx` may name a compunit's own file-scope
        // `@`/`%` (its authoritative storage is the cell in `unit_lexicals`,
        // not `env[var_name]` — that key can hold a completely unrelated
        // same-named binding, the loading scope's own `my %items`). Every
        // helper this op delegates to below (`try_shared_hash_element_assign`,
        // `try_shared_array_element_assign`, `try_fast_hash_element_assign`,
        // `exec_index_assign_expr_named_op_inner`) is env-centric and has no
        // idea `unit_lexicals` exists, so a plain `%h{$k} = $v` on a used
        // module's own file-scope hash silently auto-vivified a brand-new,
        // disconnected env entry instead of writing through the real cell
        // (File::Temp's `%roster{$name} = $fh` inside `make-temp`, discovered
        // via the bundled-library battery gate). Mirror
        // `exec_delete_index_named_op`'s identical seed/restore for `:delete`:
        // temporarily seed env with the cell's inner container, run the op,
        // write the mutated result back through the cell, then restore env to
        // whatever it held before.
        // Borrowed from the constant pool, not copied: `code` outlives the op
        // and is a distinct borrow from `&mut self`, so this probe -- which runs
        // on EVERY element store -- no longer allocates a `String` per store.
        //
        // The same seed/restore serves a variable an escaping closure captured
        // (#9488), when this frame reaches it by name only -- a free variable,
        // with no local slot here. Its env entry is the shared `ContainerRef`
        // cell, and every env-centric check below (an immutable List/Pair/Set,
        // a `SetHash[Str]` key type, a Map, ...) classifies the value it finds
        // under the name, so each of them saw the cell instead of the
        // container and let the store through. The owning frame keeps its
        // slot-based handling: its slot holds the same cell, and the store
        // paths that know about slots already write through it.
        let var_name_for_cell = crate::vm::vm_value_helpers::const_str(code, name_idx);
        let mut owner_slots: Vec<(usize, Value)> = Vec::new();
        let unit_cell = self
            .unit_lexical_container_cell_at(var_name_for_cell, target_slot)
            .or_else(|| self.capture_cell_for_element_store(code, var_sym, &mut owner_slots));
        let seeded_inner = unit_cell.as_ref().map(|cell| cell.load());
        let saved_env_entry = seeded_inner.as_ref().map(|inner| {
            let saved = self.env().get_sym(var_sym).cloned();
            self.env_mut()
                .insert(var_name_for_cell.to_string(), inner.clone());
            for (slot, _) in &owner_slots {
                self.locals[*slot] = inner.clone();
            }
            saved
        });
        let result = self.exec_index_assign_expr_named_op_seeded_inner(
            code,
            name_idx,
            is_positional,
            target_slot,
            element_share,
            held_key,
        );
        if let Some(cell) = unit_cell {
            // The owning frame's slot may have been resynced with the seeded
            // (or re-built) container by a slot-aware store path: that value
            // is then the newest, and the slot goes back to holding the cell.
            let mut slot_mutated = None;
            for (slot, original) in owner_slots {
                let current = std::mem::replace(&mut self.locals[slot], original);
                if let Some(inner) = seeded_inner.as_ref()
                    && !crate::vm::vm_method_dispatch::cheaply_unchanged(inner, &current)
                {
                    slot_mutated = Some(current);
                }
            }
            // A store path that already wrote through the cell re-installs
            // the cell itself under the name; storing that into the cell
            // would make it contain itself.
            // A store that went through the cross-thread atomic lane
            // (`shared_hash_elem_set`) wrote the result into the cell itself
            // and left the seeded env copy untouched; storing that stale copy
            // back would undo the write (#16221).
            let lane_wrote_cell = seeded_inner.as_ref().is_some_and(|inner| {
                !crate::vm::vm_method_dispatch::cheaply_unchanged(inner, &cell.load())
            });
            if let Some(mutated) = slot_mutated.or_else(|| self.env().get_sym(var_sym).cloned())
                && !matches!(mutated.view(), ValueView::ContainerRef(c) if crate::gc::Gc::ptr_eq(&c, &cell))
                && !(lane_wrote_cell
                    && seeded_inner.as_ref().is_some_and(|inner| {
                        crate::vm::vm_method_dispatch::cheaply_unchanged(inner, &mutated)
                    }))
            {
                cell.store(mutated);
            }
            // `saved_env_entry` is `Some(_)` whenever `unit_cell` is (both
            // guarded by the same `if let Some(cell) = ...` above at seed
            // time), so this `flatten()` recovers the ORIGINAL env entry —
            // `Some(Some(v))` (had one) or `Some(None)` (had none) — not a
            // "did we even seed" flag.
            match saved_env_entry.flatten() {
                Some(v) => {
                    self.env_mut().insert(var_name_for_cell.to_string(), v);
                }
                None => {
                    self.env_mut().remove(var_name_for_cell);
                }
            }
        }
        result
    }

    /// The shared cell an escaping closure's capture promoted `var_sym` to,
    /// when an element store should run against the container inside it.
    ///
    /// A frame with no slot for the name reaches it as a free variable, so the
    /// env's cell is the variable. The owning frame qualifies too for a
    /// `$`-scalar (`my $q = URI::Query.new(...)`) whose every slot holds that
    /// same cell; those slots are recorded in `owner_slots` (with their
    /// values) for the caller to restore once the store is done. An `@`/`%`
    /// owner keeps the slot-aware cell handling its store paths already have
    /// (the `:=`-bound container lane).
    // Cost: O(s + d), s = the chunk's slots for the name, d = one env probe.
    pub(super) fn capture_cell_for_element_store(
        &self,
        code: &CompiledCode,
        var_sym: Symbol,
        owner_slots: &mut Vec<(usize, Value)>,
    ) -> Option<crate::gc::Gc<crate::value::ContainerCell>> {
        let cell = match self.env().get_sym(var_sym).map(Value::view) {
            Some(ValueView::ContainerRef(cell)) => cell.clone(),
            _ => return None,
        };
        let slots = code.local_slots_of(var_sym);
        if slots.is_empty() {
            return Some(cell);
        }
        if var_sym.with_str(|n| n.starts_with(['@', '%', '&'])) {
            return None;
        }
        for &slot in slots {
            let slot = slot as usize;
            match self.locals.get(slot).map(Value::view) {
                Some(ValueView::ContainerRef(c)) if crate::gc::Gc::ptr_eq(&c, &cell) => {
                    owner_slots.push((slot, self.locals[slot].clone()));
                }
                _ => {
                    owner_slots.clear();
                    return None;
                }
            }
        }
        Some(cell)
    }

    /// The container currently mediating `target`'s element at `index`, for the
    /// one shape a `Proxy` element can be reached by: a plain `@`/`%` container
    /// (or a cell holding one) under a simple `Int`/`Str` subscript. Every other
    /// shape -- a slice subscript, a `Junction`/`Whatever`/`Range` index, a
    /// nested or multi-dimensional path, a tied or `Seq` target -- returns
    /// `None`, so the caller falls through to the ordinary store paths.
    ///
    /// The slot is unwrapped through any alias cells, because the two `:=` bind
    /// spellings install the `Proxy` at different depths: `@a[0] := Proxy.new(...)`
    /// installs the `Proxy` itself, while `@a[0] := $p` -- binding a variable
    /// whose own container is that `Proxy` -- aliases it through the ordinary
    /// `ContainerRef` cell the element-bind machinery uses for any lexical. Both
    /// spellings mean the same thing in Raku, so both must find the same
    /// mediating container here; reading only the outer layer made the `$p`
    /// spelling miss it and fall through to a store that replaced the binding.
    pub(crate) fn existing_element_container(
        target: &Value,
        index: &Value,
        is_positional: bool,
    ) -> Option<Value> {
        /// Unwrap alias cells to the container that actually mediates a store.
        /// Bounded so a cell cycle cannot spin.
        fn unwrap_alias_cells(mut v: Value) -> Value {
            for _ in 0..16 {
                if !matches!(v.view(), ValueView::ContainerRef(_)) {
                    break;
                }
                v = v.into_deref();
            }
            v
        }
        let target = target.clone().into_deref();
        if is_positional {
            let ValueView::Int(i) = index.view() else {
                return None;
            };
            let ValueView::Array(items, _) = target.view() else {
                return None;
            };
            let i: usize = i.try_into().ok()?;
            items.items().get(i).cloned().map(unwrap_alias_cells)
        } else {
            let key = match index.view() {
                ValueView::Str(s) => s.to_string(),
                ValueView::Int(i) => i.to_string(),
                _ => return None,
            };
            let ValueView::Hash(map) = target.view() else {
                return None;
            };
            map.get(&key).cloned().map(unwrap_alias_cells)
        }
    }

    /// `NAME[key] = value`, with the value and the one key on the stack.
    // Cost: as one element store.
    pub(super) fn store_named_element(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
        is_positional: bool,
        slot: Option<u32>,
    ) -> Result<(), RuntimeError> {
        self.exec_index_assign_expr_named_op_seeded_inner(
            code,
            name_idx,
            is_positional,
            slot,
            false,
            None,
        )
    }

    fn exec_index_assign_expr_named_op_seeded_inner(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
        is_positional: bool,
        target_slot: Option<u32>,
        element_share: bool,
        held_key: Option<u32>,
    ) -> Result<(), RuntimeError> {
        // ADR-0040 slice 1: itemize the rvalue BEFORE any of the fast/slow
        // dispatch paths below run, so every element-assign destination (the
        // shared-var fast paths, the plain-hash fast path, and the full slow
        // path in vm_var_assign_index_named.rs) stores the same already-
        // itemized value — a single hook rather than patching each of the
        // dozens of `items_mut()[i] = ...` sites those paths contain.
        // Gated on a plain `Int`/`Str` index — the same "simple single
        // index" shape `elem_share_mark` below already tests — because a
        // complex index (`Array`/`Range`/`Junction`/`Whatever`/`Slip`/...)
        // may be a SLICE assignment (`@a[0,1] = (1,2),(3,4)`), whose
        // per-target element needs its OWN store-time itemization applied
        // deeper in the slow path, not a single itemization of the whole
        // RHS list here.
        // A `Pair` destination is the one shape whose subscript is NOT an
        // element slot: `Pair.AT-KEY` hands back `.value` itself, so
        // `$c[0] = 7, 8` on a Capture stores into what was captured, for the
        // same reason above the itemization hook.
        if let Some(result) =
            self.try_capture_subscript_store(code, name_idx, target_slot, is_positional)
        {
            return result;
        }
        // `my $p = (c => [1,2]); $p<c> = [3,4]` is a whole-container STORE into
        // the Array the Pair holds. Handled ABOVE the itemization hook below,
        // which exists for element slots and would nest the assigned list one
        // level deeper (`:c([[3, 4],])`).
        if !is_positional
            && self.stack.len() >= 2
            && matches!(self.stack[self.stack.len() - 1].view(), ValueView::Str(_))
            // A `:=` bind installs a container and is rejected outright further
            // down; it must not be read as a store.
            && !Self::is_bind_index_value(&self.stack[self.stack.len() - 2])
            && let Some(target) = target_slot
                .and_then(|slot| self.locals.get(slot as usize).cloned())
                .or_else(|| self.env().get_sym(code.const_sym(name_idx)).cloned())
            && let Some(aggregate) = Self::pair_subscript_aggregate(
                target.deref_container().descalarize(),
                Some(self.stack[self.stack.len() - 1].to_string_value().as_str()),
            )
        {
            self.stack.pop();
            let val = self.stack.pop().unwrap_or(Value::NIL);
            let val = self.fetch_proxy_for_store(val)?;
            crate::vm::vm_var_assign_index_named::store_into_pair_aggregate(
                &aggregate,
                val.clone(),
            );
            self.stack.push(val);
            return Ok(());
        }
        {
            let stack_len = self.stack.len();
            if stack_len >= 2
                && matches!(
                    self.stack[stack_len - 1].view(),
                    ValueView::Int(_) | ValueView::Str(_)
                )
            {
                let old = std::mem::replace(&mut self.stack[stack_len - 2], Value::NIL);
                // ADR-0040's store boundary, Proxy half: an element is a
                // `Scalar` container, so a `Proxy` rvalue is FETCHed here and
                // the plain value is what lands (`@a[0] = Proxy.new(...)`).
                // Rakudo keeps the Proxy object `.VAR` hands back in a HASH
                // value (`%h<k> = $q.VAR`) but FETCHes it into an array
                // element (#15893).
                let old = if is_positional {
                    self.fetch_proxy_for_store(old)?
                } else {
                    self.fetch_proxy_for_scalar_store(old)?
                };
                // An element ASSIGNMENT stores a COPY; only a `:=` bind (which
                // arrives wrapped in a bind marker, so it is
                // untouched here) aliases. The RHS can BE a first-class element
                // cell when it came from a read that does not decontainerize --
                // a method return, most visibly `.value` on a Pair carrying an
                // element container (ADR-0036). Storing that cell would make
                // every later write to the source rewrite this element.
                let old = old.into_copied_element();
                // `$seq[0] = 1, 2` with an Array in `$seq[0]` is a list
                // assignment: `try_seq_element_cell_assign` decides.
                let deals_out = is_positional
                    && matches!(old.view(), ValueView::Array(_, kind) if !kind.is_itemized())
                    && target_slot
                        .and_then(|slot| self.locals.get(slot as usize))
                        .or_else(|| self.env().get_sym(code.const_sym(name_idx)))
                        .is_some_and(|held| {
                            held.with_deref(|held| {
                                matches!(held.descalarize().view(), ValueView::Seq(_))
                            })
                        });
                self.stack[stack_len - 2] = if deals_out {
                    old
                } else {
                    old.itemize_for_element_store()
                };
            }
        }
        // A named receiver that holds a `Seq` is decided per ELEMENT by
        // `try_seq_element_cell_assign`: an element-producing `Seq`
        // (`my \s = @a.values; s[0] = "x"`) writes THROUGH the producer's
        // element cells, exactly as the computed-target spelling
        // (`(@a.values)[0] = "x"`) already did, and any other materialized
        // element is refused ("Cannot modify an immutable Int (1)"). Nothing
        // below knows how to store into a `Seq`, so without this the write was
        // silently dropped. Checked before the fast paths, which all assume an
        // Array/Hash target.
        //
        // The `Proxy` destination check below shares this one target lookup, so
        // the pair costs the hot element-assign path a single resolve, not two.
        if self.stack.len() >= 2
            && let Some(target) = target_slot
                .and_then(|slot| self.locals.get(slot as usize).cloned())
                .or_else(|| self.env().get_sym(code.const_sym(name_idx)).cloned())
                // A `:=`-bound Seq sits in its binding's holder (ADR-0097 §19).
                .map(|t| {
                    if t.is_bound_decont_holder() {
                        return t.deref_container();
                    }
                    // So does the sequence of a variable a closure captured.
                    if matches!(t.view(), ValueView::ContainerRef(_)) {
                        let held = t.deref_container();
                        if matches!(held.view(), ValueView::Seq(_) | ValueView::LazyList(_)) {
                            return held;
                        }
                    }
                    t
                })
        {
            if matches!(target.view(), ValueView::Seq(body)
                if body.has_element_containers() || !body.has_deferred_source())
            {
                let idx = self.stack.pop().unwrap_or(Value::NIL);
                let val = self.stack.pop().unwrap_or(Value::NIL);
                if let Some(res) =
                    self.try_seq_element_cell_assign(&target, &idx, &val, is_positional)
                {
                    res?;
                    self.stack.push(Self::itemize_value(val));
                    return Ok(());
                }
                // Not handled after all -- put the operands back untouched.
                self.stack.push(val);
                self.stack.push(idx);
            }
            // The `LazyList` twin of the `Seq` check just above: a bare
            // `LazyList` -- `my $s = gather {...}` -- is decided per element
            // the same way. See
            // `try_lazylist_element_cell_assign` for why nothing below this
            // point knows how to store into one without silently replacing
            // it.
            if matches!(target.view(), ValueView::LazyList(_))
                || matches!(target.view(), ValueView::Seq(body) if body.is_gather_source())
            {
                let idx = self.stack.pop().unwrap_or(Value::NIL);
                let val = self.stack.pop().unwrap_or(Value::NIL);
                if let Some(res) =
                    self.try_lazylist_element_cell_assign(&target, &idx, &val, is_positional)?
                {
                    res?;
                    self.stack.push(Self::itemize_value(val));
                    return Ok(());
                }
                // Not handled after all -- put the operands back untouched.
                self.stack.push(val);
                self.stack.push(idx);
            }
            // ADR-0040 §9, seen from the DESTINATION side. §9's exclusion says a
            // `:=` bind installs the `Proxy` itself, so an element can
            // legitimately BE a `Proxy` container (`@a[0] := $p`). Such an
            // element mediates its own store, exactly like a `Proxy`-bound
            // scalar local (`exec_set_local_op`): `@a[0] = 20` must fire that
            // `Proxy`'s `STORE`, not overwrite the container with a plain value.
            // Checked here, before the fast paths and the slow path, because
            // every one of them ends in a plain `items_mut()[i] = ...` /
            // `insert(k, v)` that would replace it -- the same "one hook above
            // the dispatch" shape slice 1's itemization uses. A `:=` bind (a
            // bind marker) is deliberately excluded:
            // it is installing a container, not storing.
            if self.try_slice_store_over_proxy(
                code,
                name_idx,
                is_positional,
                target_slot,
                &target,
            )? {
                return Ok(());
            }
            let stack_len = self.stack.len();
            if stack_len >= 2
                && !Self::is_bind_index_value(&self.stack[stack_len - 2])
                && let Some(existing) = Self::existing_element_container(
                    &target,
                    &self.stack[stack_len - 1],
                    is_positional,
                )
                && matches!(existing.view(), ValueView::Proxy { storer, .. } if !storer.is_nil())
            {
                self.stack.pop();
                let val = self.stack.pop().unwrap_or(Value::NIL);
                // STORE only: the value is the Proxy, FETCHed when something
                // reads it (#18337).
                loan_env!(self, store_proxy_lvalue(&existing, val.clone()))?;
                // The STORE may have written a caller lexical by name (the same
                // drain the scalar Proxy-store site runs).
                self.apply_pending_rw_writeback(code);
                self.stack.push(Self::stored_proxy_answer(&existing, val));
                return Ok(());
            }
        }
        // Slice 2b: `@aoa[i] = @row` / `%h<k> = @row` was compiled as a `:=` bind
        // (so the bind machinery installs a shared `ContainerRef` cell and
        // promotes the source) with `element_share` set. Capture which
        // element to mark as a `=` value share — a simple Int/Str subscript — so
        // a later non-share reassignment REPLACES the slot instead of writing
        // through the shared cell. Complex subscripts keep pure `:=` semantics.
        let elem_share_mark: Option<String> = if element_share {
            self.stack.last().and_then(|idx| match idx.view() {
                ValueView::Int(n) if n >= 0 => Some(idx.to_string_value()),
                ValueView::Str(_) => Some(idx.to_string_value()),
                _ => None,
            })
        } else {
            None
        };
        // The container the element already has (`my $q := @b[0]`): it holds the
        // share, where the bind machinery puts the source's cell in its place.
        let own_cell = elem_share_mark.as_ref().and_then(|key| {
            let target = match target_slot {
                Some(slot) => self.locals.get(slot as usize)?.clone(),
                None => self.env().get_sym(code.const_sym(name_idx))?.clone(),
            };
            let element = match target.deref_container().view() {
                ValueView::Array(items, _) => items.get(key.parse::<usize>().ok()?)?.clone(),
                ValueView::Hash(entries) => entries.get(key)?.clone(),
                _ => return None,
            };
            match element.view() {
                ValueView::ContainerRef(cell)
                    if !element.is_element_share_word()
                        && cell.readonly_kind().is_none()
                        && is_scalar_content(&cell.load()) =>
                {
                    Some(cell.clone())
                }
                _ => None,
            }
        });
        // --- Track C: shared hash/array element assignment across threads ---
        // `%h{$k} = $v` / `@a[$i] = $v` inside a `start` block must write through
        // the shared cell so concurrent threads all land (snapshot semantics
        // otherwise lose updates).
        // A node `does` composed roles onto stores through its roles'
        // `ASSIGN-KEY` / `ASSIGN-POS`, which no lane below serves (#21224).
        let composed = self.named_target_is_composed(code, name_idx, target_slot);
        if !composed && let Some(result) = self.try_shared_hash_element_assign(code, name_idx) {
            return result;
        }
        if !composed && let Some(result) = self.try_shared_array_element_assign(code, name_idx) {
            return result;
        }
        // --- Fast path for simple hash element assignment ---
        // Handles the common case: %h{$key} = $val with no type constraints,
        // no binding, no special containers. Skips ~16 HashMap lookups.
        if !composed
            && let Some(result) =
                self.try_fast_hash_element_assign(code, name_idx, is_positional, target_slot)
        {
            return result;
        }
        // --- Fast path for simple positional array element assignment ---
        // The Positional twin of the hash lane above: `@a[$i] = $v` on a plain,
        // untyped, unbound array with an in-range Int index is a `Vec` slot
        // write, not a re-derivation of the variable's declaration (#8069 §2).
        // `elem_share_mark` is passed through because this lane cannot honour a
        // pending `=`-element share and must decline when one is set.
        if !composed
            && let Some(result) = self.try_fast_array_element_assign(
                code,
                name_idx,
                is_positional,
                target_slot,
                elem_share_mark.is_some(),
            )
        {
            return result;
        }
        // Save type metadata and container default by pointer BEFORE the
        // inner op runs. Auto-vivification and Arc::make_mut may
        // reconstruct the array Arc, changing the pointer used as the
        // metadata key. Reapply them on the final container so typed-array
        // hole semantics and `is default(...)` are preserved.
        let save_var_name = crate::vm::vm_value_helpers::const_str(code, name_idx);
        let save_var_sym = code.const_sym(name_idx);
        // The slow path below resolves the target by name. For a local the
        // slot is the authority: a typed `:=` bind (`my CArray[uint8] $a :=
        // ...`) stores the instance in the slot while this frame's env entry
        // still holds the declaration's type object, which the store then
        // dispatched on, and the write-back below copied into the slot (#20426).
        if let Some(slot) = target_slot
            && let Some(local) = self.locals.get(slot as usize)
            && let Some(bound) = self.env().get_sym_in_frame(save_var_sym)
            && matches!(
                local.view(),
                ValueView::Instance { .. } | ValueView::Mixin(..)
            )
            && !local.same_binding(bound)
        {
            let local = local.clone();
            self.env_mut().insert_sym(save_var_sym, local);
        }
        // Hash type metadata (including the object-hash key constraint) is now
        // embedded in `HashData` and travels with the hash across copy-on-write,
        // so the old name-based reconcile healing is no longer needed.
        let saved_type_meta_outer = self
            .env()
            .get_sym(save_var_sym)
            .cloned()
            .and_then(|v| self.types.container_type_metadata(&v));
        // Guard against stale pointer-keyed defaults (Arc reuse across
        // allocations): only trust the saved default when a name-based
        // var_default is also registered.
        let saved_default_outer = if self.var_default(save_var_name).is_some() {
            self.env()
                .get_sym(save_var_sym)
                .and_then(|v| self.container_default(v))
        } else {
            None
        };
        // Hash-subclass element assignment temporarily projects the Instance
        // into a plain Hash for the generic hash store below. Keep the original
        // object so the projection can be committed back in place afterwards:
        // replacing the closure's captured `$obj` with that temporary Hash loses
        // both its class identity and the shared scalar container that carries
        // the write back to the caller.
        let saved_hash_subclass_instance = save_var_name
            .starts_with('$')
            .then(|| self.env().get_sym(save_var_sym).cloned())
            .flatten()
            .and_then(|v| {
                let instance = v.deref_container();
                if let ValueView::Instance { class_name, .. } = instance.view()
                && self.is_container_subclass(class_name.as_str())
                // SetHash/BagHash/MixHash subclasses use their own element
                // representation; their existing assignment path deliberately
                // projects them to the corresponding builtin container.
                && !self.class_inherits_from_immutable_setty(class_name.as_str())
                {
                    Some(instance)
                } else {
                    None
                }
            });
        let result = self.exec_index_assign_expr_named_op_inner(
            code,
            name_idx,
            is_positional,
            target_slot,
            element_share,
            held_key,
        );
        if result.is_ok()
            && let Some(instance) = saved_hash_subclass_instance
            && let ValueView::Instance { attributes, .. } = instance.view()
            && let Some(ValueView::Hash(hash)) = self.env().get_sym(save_var_sym).map(Value::view)
        {
            attributes.commit_attrs(hash.map.clone().into());
            self.env_mut().insert(save_var_name.to_string(), instance);
        }
        // Restore metadata on the post-assignment container when the
        // identity-keyed map lost it OR holds a stale entry. Copy-on-write
        // changes the hash's Arc pointer (the metadata key), and freed pointers
        // get reused by later allocations carrying *different* stale metadata,
        // so a mere `.is_none()` check leaves a reused pointer's wrong entry in
        // place — re-register whenever the current entry differs from the value
        // saved before the assignment. Object-hash element reads (`%h{$int}`)
        // detect their key constraint only through this pointer-keyed metadata
        // (the read op has no variable name to fall back on), so a stale/lost
        // entry silently degrades them to string-keyed lookups returning Nil.
        if let Some(info) = saved_type_meta_outer
            && let Some(container) = self.env().get_sym(save_var_sym).cloned()
            && self.types.container_type_metadata(&container).as_ref() != Some(&info)
        {
            // Hashes embed metadata in `HashData`, so the re-tagged value must
            // be written back into both env and the fast-path local slot
            // (`tag_container_metadata` returns the same Arc for non-hash
            // containers, whose Arc-pointer side table is updated in place).
            let tagged = self.tag_container_metadata(container, info);
            self.env_mut()
                .insert(save_var_name.to_string(), tagged.clone());
            self.locals_set_by_name(code, save_var_name, tagged);
        }
        if let Some(def) = saved_default_outer
            && let Some(container) = self.env().get_sym(save_var_sym).cloned()
            && self.container_default(&container).is_none()
        {
            let tagged = self.tag_container_default(container, def);
            self.env_mut()
                .insert(save_var_name.to_string(), tagged.clone());
            self.locals_set_by_name(code, save_var_name, tagged);
        }
        // Object-hash original keys are embedded in `HashData` and travel with
        // the hash across copy-on-write, so no pointer migration is needed.
        // Slice 2b: now that the shared cell is installed in the element, record
        // it as a `=` value share so a later non-share reassignment replaces it.
        if result.is_ok()
            && let Some(encoded) = elem_share_mark
        {
            // ADR-0079 slice 3: the element is a `Scalar` holder in raku, so
            // its copy of the shared cell's word reads itemized; the source
            // variable's own word stays plain.
            if let Some(container) = self.env().get_sym(save_var_sym) {
                container
                    .deref_container()
                    .itemize_shared_element(&encoded, own_cell.as_ref());
            }
            // That itemized word is also the share mark
            // (`Value::is_element_share_word`): nothing name-keyed to record.
            self.array_share_active = true;
        }
        // Object index-assign (`$obj[i] = v` / `$obj{k} = v` dispatching
        // ASSIGN-POS/ASSIGN-KEY to an Instance or Mixin that does Positional/
        // Associative) writes the mutated object back into `env[var]` but the
        // inner op does not refresh the caller's local slot. The default build's
        // blanket env reconcile carries this; make it a precise slot write-through
        // so the `MUTSU_NO_BLANKET_RECONCILE` single-store path (and the eventual
        // `env_dirty` removal) keeps the slot coherent. Plain Array/Hash element
        // assigns already update the slot via the fast paths and never reach here
        // as an Instance/Mixin, so this only fires for object subscript targets.
        // `self` is the frame record's alone (ADR-14843): an env `self` is a
        // leftover of a closure-captured environment (an attribute's `compose`
        // closure) and written into the slot it would replace the invocant
        // for the rest of the method.
        // Only the running frame's own binding is the store's result: past
        // the frame root the chain reaches the callers' tiers, and a caller's
        // same-named variable (the mainline's `my $b`, while a sub stores into
        // its own `my Buf $b`) would overwrite the slot (#19186).
        if result.is_ok()
            && save_var_sym != crate::symbol::wk::self_()
            && let Some(v) = self.env().get_sym_in_frame(save_var_sym)
            && matches!(v.view(), ValueView::Instance { .. } | ValueView::Mixin(..))
        {
            let v = v.clone();
            self.locals_set_by_name(code, save_var_name, v);
        }
        result
    }
}

/// Whether `value` is an instance of a user class inheriting `Map` (its
/// entries live in a Map-tagged backing hash), as opposed to a `Hash`
/// subclass, whose entries are writable.
// Cost: O(1).
fn is_map_subclass_instance(value: &Value) -> bool {
    let ValueView::Instance { attributes, .. } = value.view() else {
        return false;
    };
    attributes
        .as_map()
        .get(crate::symbol::wk::hash_storage())
        .is_some_and(|storage| {
            matches!(storage.view(), ValueView::Hash(h) if h.declared_type.as_deref() == Some("Map"))
        })
}

/// Whether a cell holding `held` is a Scalar: an Array's or a Hash's own cell
/// holds it bare (`@b[0] := @a`).
// Cost: O(1).
fn is_scalar_content(held: &Value) -> bool {
    match held.view() {
        ValueView::Array(_, kind) => !kind.is_real_array() || kind.is_itemized(),
        ValueView::Hash(_) => held.hash_is_itemized(),
        ValueView::Proxy { .. } | ValueView::HashEntryRef { .. } => false,
        ValueView::ContainerRef(_) => held.container_ref_is_itemized(),
        _ => true,
    }
}
