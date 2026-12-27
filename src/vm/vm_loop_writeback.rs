use super::*;

impl Interpreter {
    /// Write a mutated whole-container topic back to its source variable after a
    /// `given`/`with` block: `given @a { .push(4) }` aliases `@a`, so a container
    /// mutation through `$_` must propagate. Only for `@`/`%`-sigil sources
    /// (whole-container topicalization); skipped when the topic is unchanged
    /// (same `Arc`) so a read-only `given` stays a no-op.
    pub(super) fn write_back_given_topic(
        &mut self,
        code: &CompiledCode,
        source: &Option<String>,
        source_slot: Option<u32>,
        pointy_param: &Option<String>,
        captured_pointy_value: Option<Value>,
        pointy_entry_value: Option<&Value>,
    ) -> Result<(), RuntimeError> {
        let Some(source) = source else {
            return Ok(());
        };
        // A whole-container (`@`/`%`) topic without a pointy param writes back
        // through this function; a plain scalar topic (`given $x {...}`)
        // instead writes back live at each `$_` assignment via
        // `topic_source_var` (see the opcode that assigns `$_`), so this
        // function is a no-op for it. A scalar POINTY param (`given $x -> $v
        // {...}`) is different: `$v` is a distinct lexical, not literally
        // `$_`, so it never goes through that live path and genuinely needs
        // this deferred writeback — do not gate it out by sigil.
        if !source.starts_with('@') && !source.starts_with('%') && pointy_param.is_none() {
            return Ok(());
        }
        // §1.4: with shadow slots active, target the compile-time-baked slot —
        // the by-name `position` search resolves a shadowed source to the OUTER
        // slot. OFF keeps `None` = the by-name path, byte-identical.
        let eff_slot = if crate::compiler::shadow_slots_active() {
            source_slot
        } else {
            None
        };
        // For a pointy block, write back the bound parameter's final value
        // (`@p` after `@p.push`, `$v` after `$v += 10`); otherwise the topic
        // `$_`. The pointy param's value is `captured_pointy_value`, taken by
        // `exec_given_op`'s caller from `given_pointy_captured` — its slot is
        // read exactly once, by `exec_block_local_scope_op`, right before
        // that scope Nil-resets it (see `given_pointy_capture_slots`'s doc
        // comment); `env` is consulted only as a fallback for the (should not
        // happen in practice) case where no capture was recorded.
        let current = match pointy_param {
            Some(p) => captured_pointy_value.or_else(|| self.get_env_with_main_alias(p)),
            None => self.env().get("_").cloned(),
        };
        let Some(current) = current else {
            return Ok(());
        };
        // A scalar pointy param left at its entry value was never written:
        // the source keeps whatever it holds now, including a `:=` rebind
        // made inside the block.
        if let Some(entry) = pointy_entry_value
            && loop_var_unchanged(&current, entry)
        {
            return Ok(());
        }
        if let Some(orig) = self.get_env_with_main_alias(source)
            && loop_var_unchanged(&current, &orig)
        {
            return Ok(());
        }
        if !source.starts_with(['@', '%']) {
            self.check_topic_source_type(source, &current)?;
        }
        self.set_env_with_main_alias(source, current.clone());
        self.write_local_slot_or_name(code, eff_slot, source, current);
        Ok(())
    }

    /// Assign the final value of a pointy parameter to the element whose own
    /// container `cell` the topicalizer was given (`given %h<a> -> $v is rw`).
    // Cost: O(1), plus the walk of a deferred element's path.
    pub(super) fn write_back_element_cell(
        &mut self,
        cell: &Value,
        captured: Option<Value>,
        entry: Option<&Value>,
    ) -> Result<(), RuntimeError> {
        let Some(current) = captured else {
            return Ok(());
        };
        if entry.is_some_and(|entry| loop_var_unchanged(&current, entry)) {
            return Ok(());
        }
        let current = current.into_deref();
        match cell.view() {
            ValueView::ContainerRef(cell) => {
                let checked = self.coerce_container_cell_store(&cell, current)?;
                Value::store_through_cell(&cell, &checked);
            }
            _ => {
                if let Some(terminal) = self.entry_terminal(cell)? {
                    self.materialize_entry_cell(&terminal, current)?;
                }
            }
        }
        Ok(())
    }

    /// Write the final `$_` back to an lvalue container element (`given %h<k>`
    /// / `given @a[i]`). The element source is `(container var, index,
    /// positional)`. This makes both `$_ = ...` (whole reassign) and container
    /// mutations (`.push`) propagate to the original element, matching Raku's
    /// aliasing of an element topic.
    pub(super) fn write_back_element_source(
        &mut self,
        code: &CompiledCode,
        src: &(String, Vec<(Value, bool)>),
        pointy_param: &Option<String>,
        orig: Option<&Value>,
        captured_pointy_value: Option<Value>,
        container_override: Option<&Value>,
    ) {
        let (container, path) = src;
        // For a pointy block, write back the bound parameter's final value;
        // otherwise the topic `$_`. See `write_back_given_topic`'s matching
        // comment: `captured_pointy_value` is the slot's value, read exactly
        // once right before `exec_block_local_scope_op` Nil-resets it.
        let current = match pointy_param {
            Some(p) => captured_pointy_value.or_else(|| self.get_env_with_main_alias(p)),
            None => self.env().get("_").cloned(),
        };
        let Some(current) = current else {
            return;
        };
        // The writeback stores the topic's VALUE, never its container. The body
        // can leave `$_` holding a `ContainerRef` cell — `given %h<k> { %h<k>
        // := $_ }` installs one shared cell at the element and in `$_` — and
        // storing that cell through the element's own cell made it contain
        // itself, so the next read recursed until the stack overflowed (PURL's
        // `%args<name> := $_ with ...`).
        let current = if current.is_container_ref() {
            current.deref_container()
        } else {
            current
        };
        // If the body never changed the topic from the value bound on entry, the
        // writeback is a no-op. Skip it: assigning the same value back into a
        // read-only aggregate element (a grammar Match subcapture — `given
        // $cc<scheme>`, whose `$cc` is a `Match`, not a mutable Hash) would
        // autovivify a fresh Hash and destroy the whole `$cc`. `given %h<k>`
        // still writes back whenever `$_` was actually reassigned.
        if let Some(orig) = orig
            && loop_var_unchanged(&current, orig)
        {
            return;
        }
        let is_attr = Self::attr_twigil_base(container).is_some();
        let Some(mut cval) = container_override.cloned().or_else(|| {
            if is_attr {
                // An attribute container lives in `self`'s attribute cell.
                self.read_self_attr_cell(container)
            } else {
                self.get_env_with_main_alias(container)
            }
        }) else {
            return;
        };
        // Only a genuine mutable Array/Hash (or a cell wrapping one) is a
        // writable element target here. A read-only aggregate — a grammar Match
        // subcapture, `given $cc<scheme>` / `given $cc[0]` where `$cc` is a
        // `Match` (a `ValueView::Instance`, not an Array/Hash) — is NOT: the
        // no-op `assign_into_nested_container` leaves `cval` untouched, but the
        // unconditional `set_env` re-store below still clobbered `$cc` (via the
        // element/topic scope bookkeeping). Skip the whole writeback for such a
        // container; its elements were never assignable in the first place.
        if !is_writable_element_container(&cval) {
            return;
        }
        // The element indices are already-resolved existing slots, so the
        // autoviv reservation cannot realistically fail; this writeback
        // teardown has no error channel, so discard the Result.
        assign_element_source_path(&mut cval, path, current);
        if is_attr {
            self.write_self_attr_cell(container, cval.clone());
        }
        self.set_env_with_main_alias(container, cval.clone());
        self.update_local_if_exists(code, container, &cval);
    }

    /// When iterating an immutable Mix/Set/Bag via `.values`/`.kv`/`.pairs` with
    /// a writable (sigilless / `is rw`) alias, the aliased weight is immutable —
    /// modifying it must raise X::Assignment::RO (matching Raku). Compare each
    /// alias param against the value it was bound to this iteration; return the
    /// error if any was changed. The topic (`$_`) case is handled separately by
    /// `topic_readonly`, so this only needs the named/multi-param forms.
    pub(super) fn immutable_quant_param_mutation(
        &self,
        param_name: Option<&str>,
        multi_param_names: &[String],
        item: &Value,
        chunk_before: Option<&[Value]>,
    ) -> Option<RuntimeError> {
        let changed =
            |name: &str, bound: &Value| self.env().get(name).is_some_and(|cur| cur != bound);
        if !multi_param_names.is_empty() {
            if let ValueView::Array(chunk, _) = item.view() {
                for (i, name) in multi_param_names.iter().enumerate() {
                    // A writable multi-parameter binds its chunk slot RAW
                    // (ADR-0045 row 16), so the assignment lands in a cell the
                    // bind promoted the slot to and never reaches `env`. The
                    // pre-body snapshot is what still sees it; `env` only
                    // answers for the parameter forms that bind by value.
                    if let Some(before) = chunk_before.and_then(|b| b.get(i)) {
                        if chunk
                            .items()
                            .get(i)
                            .is_some_and(|now| now.deref_container() != *before)
                        {
                            return Some(RuntimeError::assignment_ro(Some(name)));
                        }
                        continue;
                    }
                    if let Some(bound) = chunk.items().get(i)
                        && changed(name, bound)
                    {
                        return Some(RuntimeError::assignment_ro(Some(name)));
                    }
                }
            }
            return None;
        }
        if let Some(name) = param_name
            && changed(name, item)
        {
            return Some(RuntimeError::assignment_ro(Some(name)));
        }
        None
    }

    /// Write a rebuilt container value back to a for-loop `source` variable.
    /// When the source holds a shared `ContainerRef` cell (a `:=`-bound array /
    /// hash that env↔locals share — Stage 1), write THROUGH the cell so the
    /// bound source observes the mutation without rebinding either variable.
    /// Otherwise fall back to the plain env + local-slot update.
    pub(super) fn write_back_container_source(
        &mut self,
        code: &CompiledCode,
        source: &str,
        source_slot: Option<u32>,
        raw_source: &Option<Value>,
        updated_value: Value,
    ) {
        if let Some(ValueView::ContainerRef(arc)) = raw_source.as_ref().map(Value::view) {
            arc.lock().unwrap().clone_from(&updated_value);
        } else {
            // Into the array itself: a closure's own `env` entry is only one of
            // its holders (`my &f = { $_ = 4 for @c.values }`).
            let updated_value = raw_source
                .as_ref()
                .and_then(|current| Self::container_rebuild_in_place(current, &updated_value))
                .unwrap_or(updated_value);
            // §1.4: prefer the compile-time-baked slot under the shadow-slot
            // gate (a shadowed source name occupies several slots and the
            // by-name `position` search hits the outer one); OFF passes `None`
            // = the original by-name update, byte-identical.
            let eff_slot = if crate::compiler::shadow_slots_active() {
                source_slot
            } else {
                None
            };
            self.set_env_with_main_alias(source, updated_value.clone());
            self.write_local_slot_or_name(code, eff_slot, source, updated_value);
        }
    }

    #[allow(clippy::too_many_arguments)]
    pub(super) fn write_back_for_topic_item(
        &mut self,
        code: &CompiledCode,
        source_var: &Option<String>,
        source_slot: Option<u32>,
        param_name: Option<&str>,
        idx: usize,
        reversed: bool,
        total_items: usize,
        values_mode: bool,
        hash_keys: &Option<Vec<String>>,
    ) {
        let Some(source) = source_var else {
            return;
        };
        // `$_ = X for %h.values` / `for %h.values -> $v { $v = X }`: the loop
        // variable aliases a hash *value*, so write it back to the source hash
        // by the pre-captured key order. Bare `for %h` (Pairs) and `.keys` do
        // not reach here (no values_mode tag).
        if source.starts_with('%') {
            if values_mode {
                self.write_back_hash_value_item(code, source, param_name, idx, hash_keys);
            }
            return;
        }
        // A SIGILED scalar source (`"$h"`) is the deref'd-container tag emitted
        // for `for @$h` / `for $h.list`: the loop iterates the scalar's inner
        // array, so a mutated topic writes back into that element THROUGH the
        // shared node (container identity — every holder observes it), never
        // wholesale into the scalar. `$_ .= uc for @$hdr` is Text::CSV's
        // header munge (91_csv_cb.t tests 20-23).
        if let Some(bare) = source.strip_prefix('$') {
            // Only the implicit-topic form writes back (`$_ .= uc for @$hdr`).
            // A named param (`for $l.list -> $v { }`) keeps the pre-existing
            // no-writeback behavior for this iterable shape: the bound value of
            // a merely-FETCHed Proxy element differs from the element, and
            // "different" here must not replace the Proxy with its fetched
            // value (t/proxy-list-transparency.t).
            if param_name.is_some() {
                return;
            }
            let loop_var = "_";
            let Some(current_topic) = self.env().get(loop_var).cloned() else {
                return;
            };
            // A plain scalar local is slot-only (never mirrored to env), so
            // resolve the holder through its local slot first; the env read
            // covers globals and `:=`-bound cells.
            let source_local = self.find_local_slot(code, bare);
            let raw_source = source_local
                .and_then(|s| self.locals.get(s))
                .filter(|v| !v.is_nil())
                .cloned()
                .map(Some)
                .unwrap_or_else(|| self.get_env_with_main_alias(bare));
            // The scalar may hold the array itemized (`Scalar(Array)`) or via a
            // `ContainerRef` cell — strip both wrappers to the backing array.
            let Some((items, kind)) = raw_source
                .as_ref()
                .and_then(|v| v.deref_container().into_descalarized().into_array())
            else {
                return;
            };
            let actual_idx = if reversed && total_items > 0 {
                total_items - 1 - idx
            } else {
                idx
            };
            // The probe and the copy read the live node; see the `@` path.
            let structure = crate::value::container_lock::ContainerStructGuard::acquire(
                crate::gc::Gc::as_ptr(&items) as usize,
            );
            if actual_idx >= items.len()
                || loop_var_unchanged(&current_topic, &items[actual_idx])
                // A Proxy element mediates its own STORE; replacing it with the
                // topic (its FETCHed value on a read-only pass) would destroy
                // the Proxy.
                || matches!(items[actual_idx].view(), ValueView::Proxy { .. })
            {
                return;
            }
            // Same rebuild-and-store as the `@`-source path below: clone the
            // ArrayData (keeping its kind/metadata, so the scalar's itemization
            // survives) with the one mutated element, and let
            // `write_back_container_source` update env, the local slot, and a
            // `ContainerRef` cell uniformly.
            let mut new_data = (*items).clone();
            drop(structure);
            new_data.replace_elem_raw(actual_idx, current_topic);
            let mut updated_value = Value::array_with_kind(crate::gc::Gc::new(new_data), kind);
            // Keep the scalar's itemization wrapper if it had one.
            if raw_source
                .as_ref()
                .is_some_and(|v| matches!(v.view(), crate::value::ValueView::Scalar(_)))
            {
                updated_value = Value::scalar(updated_value);
            }
            self.write_back_container_source(code, bare, None, &raw_source, updated_value);
            return;
        }
        // A scalar source iterated via `.values` binding a mutable QuantHash is
        // written back by `write_back_quanthash_value_item`, called *before* the
        // body-result match (its coercion can raise X::Str::Numeric, which must
        // flow through the loop's shared error cleanup). So nothing to do here.
        if !source.starts_with('@') {
            return;
        }
        // The loop variable written back to the source element is the named
        // param (`for @m -> @row {...}` / `-> $row {...}` — Raku aliases the
        // element, so `.push`/`@row[0]=v` propagate), or otherwise the implicit
        // topic `$_` (`for @m {...}`).
        let loop_var = param_name.unwrap_or("_");
        let Some(current_topic) = self.env().get(loop_var).cloned() else {
            return;
        };
        // The source may hold a shared `ContainerRef` cell rather than a bare
        // Array — a `:=`-bound array (`my @a := @b`) cell-izes both vars so they
        // share one outer cell (Stage 1 / env-locals coherence). Deref to inspect
        // the inner Array; when present, the rebuilt array must be written THROUGH
        // the cell so the bound source (`@b`) observes the topic mutation.
        // §1.4: under the shadow-slot gate, read the baked slot first — the env
        // entry for a shadowed name may hold a stale/other-slot Arc (clobbered
        // by the whole-locals `sync_env_from_locals` broadcast), so rebuilding
        // from it would base the writeback on the wrong array.
        let slot_source = if crate::compiler::shadow_slots_active() {
            source_slot
                .and_then(|s| self.locals.get(s as usize))
                .filter(|v| !v.is_nil())
                .cloned()
        } else {
            None
        };
        let raw_source = slot_source.or_else(|| self.get_env_with_main_alias(source));
        let Some((items, kind)) = raw_source
            .as_ref()
            .and_then(|v| v.deref_container().into_array())
        else {
            return;
        };
        let actual_idx = if reversed && total_items > 0 {
            total_items - 1 - idx
        } else {
            idx
        };
        // A multi-dimensional shaped array iterates its leaves (#14248).
        if kind.is_shaped()
            && let Some(updated) = crate::vm::vm_loop_writeback_shaped::shaped_leaf_writeback(
                raw_source.as_ref(),
                actual_idx,
                &current_topic,
            )
        {
            if let Some(updated_value) = updated {
                self.write_back_container_source(
                    code,
                    source,
                    source_slot,
                    &raw_source,
                    updated_value,
                );
            }
            return;
        }
        // `items` is the source's live node, which another thread can be
        // restructuring (ADR-0068, #13016): probe and copy it under its stripe.
        // A leaf: nothing below runs user code until the store.
        let structure = crate::value::container_lock::ContainerStructGuard::acquire(
            crate::gc::Gc::as_ptr(&items) as usize,
        );
        if actual_idx >= items.len() {
            return;
        }
        // Skip the O(n) source rebuild when the loop variable is provably
        // unchanged — otherwise even a read-only loop (`for @a { say $_ }`) or
        // an empty body would rebuild the whole backing array every iteration,
        // making the loop O(n^2). When the value is the same (same container
        // Arc, so any in-place mutation is already visible in the source, or an
        // equal immutable scalar), the writeback is a no-op.
        if loop_var_unchanged(&current_topic, &items[actual_idx]) {
            return;
        }
        // Clone the original ArrayData (carrying its element-type / declared-type
        // / shape / default metadata) and replace only the mutated element, so a
        // mutating `for @a { $_++ }` over a native or shaped array preserves
        // `array[int]` typing and the shape (`ArrayData::new` would drop them,
        // turning `array[int]` into a bare `Array` and breaking later `.WHAT`,
        // `.raku`, and shaped `:delete`-dies behaviour).
        let mut new_data = (*items).clone();
        drop(structure);
        new_data.replace_elem_raw(actual_idx, current_topic);
        let updated_value = Value::array_with_kind(crate::gc::Gc::new(new_data), kind);
        self.write_back_container_source(code, source, source_slot, &raw_source, updated_value);
    }
}

fn assign_element_source_path(target: &mut Value, path: &[(Value, bool)], value: Value) {
    let Some((index, _positional)) = path.first() else {
        return;
    };
    let key = element_source_key(index);
    if path.len() == 1 {
        let _ =
            crate::vm::vm_var_assign_index_named::assign_into_nested_container(target, &key, value);
        return;
    }
    // A missing (or undefined) intermediate element autovivifies, shaped by
    // the next subscript, like `%f<a>[0] = 7` does.
    let existing = read_element_source_child(target, index).filter(is_writable_element_container);
    let mut child = existing.unwrap_or_else(|| {
        if path[1].1 {
            Value::real_array(Vec::new())
        } else {
            Value::hash(crate::value::HashData::default())
        }
    });
    // An intermediate element that is a shared `ContainerRef` cell (a
    // binding cell left by `%h{$k} = ...` over a captured hash) is written
    // THROUGH: the deeper store reaches the cell's content and the cell
    // stays where it is. Storing the cell back under its own key placed it
    // inside itself, a cyclic chain every later read recursed through until
    // the stack overflowed (LLM::Graph's `with %!nodes{$n}<test-function>`).
    if matches!(child.view(), ValueView::ContainerRef(_)) {
        assign_element_source_path(&mut child, &path[1..], value);
        return;
    }
    assign_element_source_path(&mut child, &path[1..], value);
    let _ = crate::vm::vm_var_assign_index_named::assign_into_nested_container(target, &key, child);
}

fn read_element_source_child(target: &Value, index: &Value) -> Option<Value> {
    let target = target.deref_container();
    let key = element_source_key(index);
    match target.view() {
        ValueView::Hash(map) => map.get(&key).cloned(),
        ValueView::Array(items, _) => key
            .parse::<usize>()
            .ok()
            .and_then(|i| items.items().get(i).cloned()),
        // A container reference should already be dereferenced above,
        // but treating a residual cell as a missing child keeps an
        // ill-shaped runtime value from becoming a Rust panic.
        ValueView::ContainerRef(_) => None,
        _ => None,
    }
}

fn element_source_key(index: &Value) -> String {
    match index.view() {
        ValueView::Int(i) => i.to_string(),
        ValueView::Str(s) => s.to_string(),
        _ => index.to_string_value(),
    }
}

/// Whether `v` is a container whose element can be assigned through the
/// `given $x<k>` / `given @a[i]` element-source writeback: a plain mutable
/// Array or Hash, or a `ContainerRef` cell wrapping one. A Match subcapture,
/// a type object, or any other `Instance` is read-only here.
fn is_writable_element_container(v: &Value) -> bool {
    match v.view() {
        ValueView::Array(..) | ValueView::Hash(..) => true,
        ValueView::ContainerRef(cell) => {
            let inner = cell.load();
            is_writable_element_container(&inner)
        }
        _ => false,
    }
}

/// Whether the loop variable still holds the same binding as the source
/// element, so writing it back would be a no-op. Conservative: returns
/// `true` only when provably unchanged (same container `Arc`, so in-place
/// mutation already reached the source; or an equal immutable scalar).
/// Anything else returns `false` and falls through to the full writeback.
pub(super) fn loop_var_unchanged(current: &Value, source_elem: &Value) -> bool {
    use std::sync::Arc;
    // The very same value, whatever its type.
    if current.nanbox_bits() == source_elem.nanbox_bits() {
        return true;
    }
    match (current.view(), source_elem.view()) {
        (ValueView::Array(a, _), ValueView::Array(b, _)) => crate::gc::Gc::ptr_eq(&a, &b),
        (ValueView::Hash(a), ValueView::Hash(b)) => crate::gc::Gc::ptr_eq(&a, &b),
        (ValueView::Str(a), ValueView::Str(b)) => Arc::ptr_eq(&a, &b) || *a == *b,
        (ValueView::Int(a), ValueView::Int(b)) => a == b,
        // By bits: `NaN` left alone is unchanged, and `-0e0` is not `0e0`.
        (ValueView::Num(a), ValueView::Num(b)) => a.to_bits() == b.to_bits(),
        (ValueView::Bool(a), ValueView::Bool(b)) => a == b,
        // Same instance object (same `Gc<InstanceAttrs>`): attribute
        // mutations write through the shared cell, so the source element
        // already observes them — the O(n) array rebuild would only re-store
        // the identical handle. A rebound loop var (`$_ = Other.new`) holds
        // a different Gc and still falls through to the writeback. Without
        // this arm, a read-only `for @instances { .method }` cloned the
        // whole backing array every iteration (O(n^2) — the dominant cost
        // of bench-class's polymorphism loop).
        (
            ValueView::Instance {
                class_name: ca,
                attributes: a,
                id: ia,
            },
            ValueView::Instance {
                class_name: cb,
                attributes: b,
                id: ib,
            },
        ) => ca == cb && ia == ib && crate::gc::Gc::ptr_eq(&a, &b),
        // Immutable-by-value variants: equal means the writeback is a no-op.
        (ValueView::Package(a), ValueView::Package(b)) => a == b,
        (ValueView::Rat(a, b), ValueView::Rat(c, d)) => a == c && b == d,
        (
            ValueView::Enum {
                enum_type: ta,
                key: ka,
                index: ia,
                ..
            },
            ValueView::Enum {
                enum_type: tb,
                key: kb,
                index: ib,
                ..
            },
        ) => ta == tb && ka == kb && ia == ib,
        (ValueView::Nil, ValueView::Nil) => true,
        // A `Pair` is a by-value variant, so the item vector holds a clone
        // of the source element and there is no pointer identity to test —
        // but equal key AND equal value means writing it back would store
        // the same thing, exactly like the `Str`/`Int`/`Rat` arms above.
        //
        // Without this arm every read-only `for` over an array of `Pair`s
        // rebuilt the whole backing `ArrayData` once per iteration (O(n²);
        // measured at 1.87s for 8 000 elements against raku's flat 0.02s),
        // AND — because `items_are_source_elements` consults this same
        // predicate — the topic was never promoted to the element container
        // in the first place, so ADR-0045's alias did not apply to a `Pair`
        // element at all. This was the single largest surviving consumer of
        // the writeback family: 137 808 of the 140 251 stores a slice-6
        // sweep of the whole roast whitelist recorded.
        //
        // A body that rebinds the topic (`$_ = other-pair`) or mutates
        // `.value` on the clone leaves the two unequal, so it still falls
        // through to the full writeback.
        (ValueView::Pair(ak, av), ValueView::Pair(bk, bv)) => ak == bk && av == bv,
        (ValueView::ValuePair(ak, av), ValueView::ValuePair(bk, bv)) => ak == bk && av == bv,
        // A shared `ContainerRef` element (the rw-alias cell `.grep` leaves
        // in its source array, or a `:=`-bound element): mutations through
        // the alias write through the cell itself, so the source element
        // already observes them. The loop var holds either the same cell
        // (Gc identity) or a dereferenced plain value — compare against the
        // cell's current content in that case. Without these arms every
        // iteration of a read-only `for` over a cell-holding array fell
        // through to the O(n) source rebuild (O(n^2) overall; a 20k-element
        // array took seconds instead of milliseconds).
        (ValueView::ContainerRef(a), ValueView::ContainerRef(b)) => crate::gc::Gc::ptr_eq(&a, &b),
        (_, ValueView::ContainerRef(cell)) => {
            let inner = cell.load();
            loop_var_unchanged(current, &inner)
        }
        // Two handles of one Seq body may differ in how they present it (an
        // itemized element, a List that is still unread).
        (ValueView::Seq(a), ValueView::Seq(b)) => Arc::ptr_eq(&a, &b),
        // Any other value is unchanged when it is the very same object: a
        // writeback would only undo a `:=` of the element (#23376).
        _ => current.same_binding(source_elem),
    }
}
