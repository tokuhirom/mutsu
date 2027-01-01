//! ADR-0045: a `for` loop parameter binds the element *container*.
//!
//! Raku binds a `for` parameter to the item the iterator yields, and when the
//! source is a real mutable `Array`/`Hash` that item **is** the element's
//! `Scalar` container. The binding is therefore an alias with the lifetime of
//! the binding, not of the loop body: a closure or `start` block that outlives
//! the iteration still writes through, a read through the alias sees a write
//! made to the element by anyone else, and a direct `@a[i] = v` in the body is
//! not reverted afterwards.
//!
//! mutsu used to bind a plain value clone and copy it back once per iteration
//! (`write_back_for_rw_param` / `write_back_for_topic_item` /
//! `write_back_hash_value_item`), rebuilding the entire backing container to
//! change one element — which is both the cause of the divergence classes in
//! ADR-0045 §1.3 and the reason a mutating loop was O(n²) (§1.5).
//!
//! This module holds the **discriminator**: which loop/source/parameter
//! combinations may have their elements promoted to first-class containers via
//! [`Value::array_slot_ref`] / [`Value::hash_slot_ref`], the primitives
//! ADR-0036 shipped and that `:=`-bound elements already exercise daily. The
//! bind site itself lives in `vm_for_loop_body.rs`.
//!
//! Slices landed here: 1 (direct array source, writable aliasing parameter),
//! 2 (`%h.values`), 3 (the implicit topic; the plain named parameter is a pure
//! deletion with no promotion at all — rows 45/46 pin that `-> $v` binds the
//! *value*), and the `$`-tagged deref'd-container shape of slice 4
//! ([`ForElementAlias::ArrayValue`], row 39).
//!
//! **The other half of slice 4 is deliberately NOT here.** `.kv`, `.reverse`,
//! `.sort` and `.values` alias through their *producers*
//! (`vm_element_producers.rs`, ADR-0036 slice 3's routing): the producer hands
//! out the element container, so the item the loop binds already carries its
//! own identity and this discriminator has nothing left to decide. That is why
//! `kv_mode` / `container_reversed` / `values_mode` still return
//! [`ForElementAlias::None`] below — not "not yet supported", but "already
//! handled one layer up". The bind site recognises such an item with
//! `binding_carries_element_cell` and retires the writeback for it just the
//! same (`vm_for_loop_body.rs`).
//!
//! Slice 6's sweep (2026-09-01) re-measured the whole of ADR-0045 §1.3 against
//! raku: all 45 rows agree.
//!
//! Slice 7 (#10349): an immutable `List`/`ItemList` source never promotes
//! (`array_is_aliasable`, `aliasable_source_array`) — it has no element
//! containers to hand out — and `for_source_is_value_sequence` tells the bind
//! site that its bare items are values, not cells.

use super::vm_control_ops::ForLoopSpec;
use super::*;
use crate::runtime::native_pos_ref::loop_slot_ref;

/// How a `for` loop's binding aliases its source's elements, decided once per
/// loop. Carrying the resolved source name (and, for a hash, the key order the
/// producer yielded) makes the per-iteration promotion a lookup rather than a
/// re-derivation.
pub(super) enum ForElementAlias {
    /// No promotion: the loop keeps the plain value bind and whatever
    /// writeback it had.
    None,
    /// A direct `@`-array source, keyed by iteration index into the array
    /// **resolved once, at loop entry**, as rakudo's iterator holds the
    /// array's storage it started with: a body that assigns the array
    /// wholesale (`@a = 7, 8`), or rebinds it, does not make the remaining
    /// iterations alias the new contents (#22125). An element store or a push
    /// into the same storage is still seen. The name spells the container in
    /// an element type-check failure.
    ArrayIndex(String, Value),
    /// A `$`-tagged deref'd-container source (`for @$s` / `for $s.list`), keyed
    /// by iteration index into the array **resolved once, at loop entry**.
    ///
    /// Re-resolving this shape by name per iteration is wrong, not merely
    /// slower: `for @$s` derefs `$s` once to pick the array it iterates, so a
    /// later write to `$s` cannot redirect the loop. The name is very often
    /// `$_` (`encode($_) for @$_` is the idiomatic recursive structure walk),
    /// and any nested loop in the body rebinds the topic -- so a by-name
    /// re-resolution aliased into whatever container the *inner* loop was
    /// walking. CBOR::Simple's Capture encoding hit exactly that: the second
    /// element of `[$list, $hash]` came back as the inner list's `[1]`.
    ArrayValue(Value),
    /// A multi-dimensional shaped array, whose leaves the loop iterates: the
    /// source and the array resolved at loop entry.
    ShapedLeaf(String, Value),
    /// A plain `$`-scalar source (`for $a -> \x`, `-> $x is rw`, `<->`). A
    /// scalar is not a container OF elements: the loop yields one item, and the
    /// container that item lives in is the variable's own. Carries the
    /// compiler-baked slot so the promotion writes the cell back where the
    /// variable is authoritative.
    ///
    /// This is what retires `store_loop_source_var` for the scalar case: the
    /// parameter binds the variable's container, so a write through it goes
    /// through the ordinary container chokepoint -- and is type-checked there,
    /// which the raw slot write never was (`my SmallInt $a; for $a -> \x
    /// { x = 1000 }` silently stored 1000 where rakudo throws).
    ScalarVar(String, Option<u32>),
    /// A `%h.values` source, keyed by the key order captured before the loop —
    /// the same order the materialized `.values` list was built from, so
    /// position `idx` names the key whose value the loop is binding.
    HashValue(String, Vec<String>),
}

impl ForElementAlias {
    pub(super) fn is_active(&self) -> bool {
        !matches!(self, Self::None)
    }

    /// The `@` source whose elements the loop aliases by index.
    // Cost: O(1).
    pub(super) fn indexed_array(&self) -> Option<&Value> {
        match self {
            Self::ArrayIndex(_, array) => Some(array),
            _ => None,
        }
    }

    /// Point a direct `@` source's plan at `detached`, the node holding the
    /// elements the loop started with after the body assigned the array
    /// wholesale (#22125, `vm_for_source_detach`).
    // Cost: O(1).
    pub(super) fn retarget_array(&mut self, detached: &Value) {
        if let Self::ArrayIndex(_, arr) = self {
            *arr = detached.clone();
        }
    }
}

impl Interpreter {
    /// Decide once per loop whether this `for` may bind element containers, and
    /// against which source.
    ///
    /// **Which parameters alias** (ADR-0045 §1.1, measured against raku, not
    /// assumed): `is rw`, `<->`, sigilless `\v` — all of which set
    /// `spec.do_writeback` — and the **implicit topic**. The plain named
    /// parameter `-> $v` is a read-only binding of the *value* and is absent
    /// here on purpose: `for @a -> $v { @a[0] = 9; say $v }` prints `1` in
    /// raku, and the deferred-read form prints `1 2` (rows 45/46).
    ///
    /// **Which sources alias here**: a direct, real, mutable, plain `Array`, the
    /// `$`-tagged deref'd-container shape (`for @$s`), or a `%h.values` over a
    /// real mutable `Hash`.
    ///
    /// The order-derived producers (`.kv`, `.reverse`, `.sort`, `.values`) are
    /// excluded on purpose and permanently: slice 4 routed them at the
    /// *producer*, so the item they yield already IS the element container and
    /// there is no index for this discriminator to reconstruct. `.pairs` /
    /// `.antipairs` yield a `Pair` *wrapping* the element, so the binding is
    /// not the element at all. A multi-parameter loop binds through the
    /// bind-prefix `Stmt::Assign`s rather than this native bind site, so it too
    /// aliases via the producer (row 16).
    #[allow(clippy::too_many_arguments)]
    pub(super) fn plan_for_element_alias(
        &self,
        code: &CompiledCode,
        spec: &ForLoopSpec,
        container_binding: Option<&str>,
        container_source_slot: Option<u32>,
        container_reversed: bool,
        arity: usize,
        param_name: Option<&str>,
        writes_back_topic: bool,
        topic_readonly: bool,
        hash_keys: Option<&[String]>,
        items: &[Value],
        live: Option<&Value>,
    ) -> ForElementAlias {
        // The compiler names the source's slot on the loop spec for a plain
        // `for $a`; for a source that reaches the loop through an expression
        // (`for do given 1 { when True { $a } }`) only the `TagContainerRef`
        // carries it. Either way the alias must update that slot along with
        // the env entry (ADR-0097 §15 env/slot invariant).
        let source_slot = spec.source_container_local.or(container_source_slot);
        // A `@`/`%`/`&`-sigil parameter binds the element's *container*, not a
        // scalar slot: `for @m -> @row { @row.push(9) }` mutates `@m` through
        // the shared `Gc` with no cell involved (rows 32/33). Promoting such an
        // element would hand the parameter a `ContainerRef` where a
        // Positional/Associative is expected, so element promotion is for
        // scalar bindings only — `$v`, `\v`, and the topic.
        let scalar_binding = !param_name.is_some_and(|n| n.starts_with(['@', '%', '&']));
        let aliasing_param = scalar_binding
            && if spec.do_writeback {
                // `is rw` / `<->` / `\v`, bound natively as a single parameter
                // (or as the topic, for a `<->` block with no signature).
                arity == 1
                    && spec.multi_param_names.is_empty()
                    && (param_name.is_some() || writes_back_topic)
            } else {
                // The implicit topic. An immutable Mix/Set/Bag source, or a
                // source whose items are provably bare values, marks the topic
                // read-only — there is no container behind those items to alias.
                writes_back_topic && !topic_readonly
            };
        // `.pairs`/`.antipairs` yield a `Pair` *wrapping* the element, so the
        // binding is not the element. `.kv` and `.reverse` are derived orders
        // that alias at the producer instead (slice 4) — declining here is what
        // lets the producer's cell reach the bind site unmodified.
        if !aliasing_param || spec.loop_var_wraps_element || spec.kv_mode || container_reversed {
            return ForElementAlias::None;
        }
        // The body cannot observe the alias (#14495): the plain value bind,
        // whose writeback is a no-op for an unchanged topic, is enough.
        if param_name.is_none() && !spec.do_writeback && spec.topic_alias_unobservable {
            return ForElementAlias::None;
        }
        let Some(source) = container_binding else {
            // A method result such as a sigilless parameter's `.list` can be
            // the original mutable Array even though it has no source name.
            // The live iterator reads this very array by index, so its cells
            // can be captured directly without reconstructing provenance.
            return live
                .filter(|array| array_is_aliasable(array, None))
                .map(|array| ForElementAlias::ArrayValue(array.clone()))
                .unwrap_or(ForElementAlias::None);
        };
        // `@a`, and `@a.list`, which re-tags the array itself: both iterate a
        // real array's elements in order, so iteration position names element
        // position. The `$`-tagged deref'd-container shape (`for @$s` /
        // `for $s.list`, ADR-0045 row 39) iterates the scalar's inner array,
        // which is the same one-for-one relationship -- it differs only in that
        // the array is captured here rather than re-resolved per iteration (see
        // `ForElementAlias::ArrayValue`).
        if source.starts_with('@') || source.starts_with('$') {
            // An explicit `$x.list` over a plain scalar yields one item that
            // is still backed by `$x`'s own Scalar container. `@$x` uses the
            // same `$` source tag but is a dereference of an inner
            // positional, so it must continue down the array-only path.
            if source.starts_with('$') && spec.scalar_list_source && items.len() == 1 {
                let bare = source.strip_prefix('$').unwrap_or(source);
                let current = source_slot
                    .and_then(|slot| self.locals.get(slot as usize).cloned())
                    .filter(|v| !v.is_nil())
                    .or_else(|| self.get_env_with_main_alias(bare));
                if current.is_some_and(|v| {
                    crate::vm::vm_loop_writeback::loop_var_unchanged(
                        items[0].descalarize(),
                        v.deref_container().descalarize(),
                    )
                }) {
                    return ForElementAlias::ScalarVar(source.to_string(), source_slot);
                }
                return ForElementAlias::None;
            }
            // `@a.values` is an identity-ordered derived producer, and its
            // routing lives with `.reverse`/`.sort` at the producer (slice 4),
            // so it is declined here for the same reason they are.
            if spec.values_mode {
                return ForElementAlias::None;
            }
            return match self.aliasable_source_array(code, source, items) {
                Some(arr) if source.starts_with('$') => ForElementAlias::ArrayValue(arr),
                Some(arr) => ForElementAlias::ArrayIndex(source.to_string(), arr),
                None => self.shaped_leaf_alias(code, source, items),
            };
        }
        // A plain `$`-scalar source. `TagContainerRef` spells such a source with
        // NO sigil (`for $a` tags `"a"`, while the deref'd-container shape
        // `for @$s` tags `"$s"` and a direct array tags `"@a"`), which is
        // exactly the discriminator: a bare name is a scalar variable, and a
        // scalar is not a container OF elements. The loop yields one item and
        // the container that item lives in is the variable's own.
        //
        // `values_mode` is excluded here for the reason spelled out just below:
        // a mutable QuantHash's `for $b.values` also tags a bare scalar name,
        // and its items are WEIGHTS, not the variable. (`kv_mode`,
        // `loop_var_wraps_element` and `container_reversed` were already
        // declined above.)
        if !source.starts_with(['@', '%', '$', '&']) && !spec.values_mode && items.len() == 1 {
            // ... and only when the loop really iterates the VARIABLE, not a
            // derived producer on it. `for $pair.value` tags the same bare name
            // and also yields one item, but that item is the pair's VALUE:
            // aliasing the variable there replaced the whole `Pair` with it
            // (`roast/S04-blocks-and-statements/pointy-rw.t`). The item-is-the-
            // source test is the scalar twin of `items_are_source_elements`.
            let current = source_slot
                .and_then(|slot| self.locals.get(slot as usize))
                .map(|v| v.deref_container())
                .filter(|v| !v.is_nil())
                .or_else(|| self.get_env_with_main_alias(source));
            // The item is itemized, what the variable holds may not be.
            if current.is_some_and(|v| {
                crate::vm::vm_loop_writeback::loop_var_unchanged(
                    items[0].descalarize(),
                    v.descalarize(),
                )
            }) {
                return ForElementAlias::ScalarVar(source.to_string(), source_slot);
            }
            return ForElementAlias::None;
        }
        // A mutable QuantHash (`for $b.values`) binds to a scalar, so it never
        // reaches here: its `container_binding` carries no `%` sigil. That is
        // the ADR-0045 §2.4 carve-out — a BagHash/MixHash *weight* is not a
        // stored element container, and `.value = 0` REMOVES the key, so it is
        // a different operation and keeps `write_back_quanthash_*`.
        if source.starts_with('%') && spec.values_mode {
            let Some(keys) = hash_keys.filter(|k| !k.is_empty()) else {
                return ForElementAlias::None;
            };
            if !self.for_source_is_aliasable_hash(code, source) {
                return ForElementAlias::None;
            }
            let first = self
                .loop_source_aggregate(code, source)
                .map(|v| v.deref_container())
                .and_then(|h| keys.first().and_then(|k| h.hash_get_str(k)));
            if items.len() != keys.len() || !items_are_source_elements(items, first) {
                return ForElementAlias::None;
            }
            return ForElementAlias::HashValue(source.to_string(), keys.to_vec());
        }
        ForElementAlias::None
    }

    /// The `Array` behind a tagged `for` source when this loop may promote its
    /// elements: a real, mutable, plain `Array` (not shaped, lazy, or
    /// native-backed) whose elements the loop iterates **one-for-one**.
    ///
    /// Factored out of [`Self::plan_for_element_alias`] so the multi-parameter
    /// plan below applies exactly the same discriminator; the two differ only in
    /// which positions they promote, never in which sources they accept.
    fn aliasable_source_array(
        &self,
        code: &CompiledCode,
        source: &str,
        items: &[Value],
    ) -> Option<Value> {
        let arr = self.resolve_for_source_array(code, source)?;
        // A leaf read of the live node; see `for_element_alias`.
        let structure = crate::value::container_lock::ContainerStructGuard::acquire_for(None, &arr);
        let (len, first, same_cells) = match arr.view() {
            ValueView::Array(data, kind) if array_kind_is_aliasable(&data, kind) => (
                data.len(),
                data.items().first().cloned(),
                items_are_cells_in_order(items, data.items()),
            ),
            _ => return None,
        };
        drop(structure);
        if items.len() != len || !same_cells || !items_are_source_elements(items, first) {
            return None;
        }
        Some(arr)
    }

    /// The alias plan of a loop over a multi-dimensional shaped array, which
    /// iterates its leaves (#14248).
    // Cost: O(1), plus resolving the source.
    fn shaped_leaf_alias(
        &self,
        code: &CompiledCode,
        source: &str,
        items: &[Value],
    ) -> ForElementAlias {
        let leaves = self.resolve_for_source_array(code, source).filter(|arr| {
            crate::value::shaped_array::shaped_array_shape(arr).is_some_and(|shape| {
                shape.len() > 1 && shape.iter().product::<usize>() == items.len()
            })
        });
        match leaves {
            Some(arr) => ForElementAlias::ShapedLeaf(source.to_string(), arr),
            None => ForElementAlias::None,
        }
    }

    /// ADR-0045 slice 6: promote a **multi-parameter** rw loop's source elements
    /// before the item vector is chunked, so the chunk the bind-prefix
    /// statements read from carries the SOURCE's element containers.
    ///
    /// A multi-parameter loop does not bind at the native bind site — it binds
    /// through `build_for_bind_stmts`'s bound declarations, which read
    /// `_[i]` out of a chunk built by `items.chunks(arity)`. That chunk is a
    /// fresh `Array`, so promoting *it* would alias the temporary, not `@a`.
    /// Promoting the items first makes `array_slot_ref`'s idempotence do the
    /// rest: the chunk holds the source's cells, the bind aliases them, and
    /// `binding_carries_element_cell` retires the writeback for the iteration.
    ///
    /// Before this, the multi-parameter arm reached raku's *write* answer by
    /// accident: the retained writeback stored the chunk's own cell **into** the
    /// source element, so a later write through the parameter did land in `@a` —
    /// but only after the iteration ended. The read direction stayed stale
    /// (`for @a -> $p is rw, $q is rw { @a[1] = 55; say $q }` printed the old
    /// value), a body that rebound the source wholesale was still clobbered by
    /// the snapshot (§1.3 class 3), and every iteration still rebuilt the whole
    /// backing `ArrayData`, so a mutating multi-parameter loop stayed O(n²)
    /// after slice 1 had removed the quadratic from every other shape.
    ///
    /// Only the positions whose parameter actually aliases are promoted.
    /// `rw_param_names` is positionally aligned with the chunk and holds `""`
    /// for a slot that is not genuinely rw, which is the same distinction
    /// `build_for_bind_stmts` makes when it decides between a raw bound
    /// declaration and a coercing `Stmt::Assign`. Promoting a non-rw slot would
    /// make a plain `-> $x` read-alias, which rows 45/46 forbid.
    pub(super) fn promote_multi_param_elements(
        &mut self,
        code: &CompiledCode,
        spec: &ForLoopSpec,
        container_binding: Option<&str>,
        container_reversed: bool,
        items: &[Value],
    ) -> Option<Vec<Value>> {
        if !spec.chunks_items()
            || !spec.do_writeback
            || spec.kv_mode
            || spec.values_mode
            || spec.loop_var_wraps_element
            || container_reversed
        {
            return None;
        }
        let arity = spec.arity.max(1) as usize;
        // Nothing to align the chunk positions against, so nothing to promote.
        // A trailing slurpy (`-> \x, *@r`) takes no position of its own.
        if spec.rw_param_names.len() < arity
            || spec.rw_param_names[arity..]
                .iter()
                .any(|name| !name.is_empty())
        {
            return None;
        }
        // An `@`/`%`/`&`-sigil parameter binds a Positional/Associative, not a
        // scalar slot — the same carve-out `plan_for_element_alias` makes.
        let promotable: Vec<bool> = spec
            .rw_param_names
            .iter()
            .enumerate()
            .map(|(i, n)| {
                !n.is_empty()
                    && !spec
                        .multi_param_names
                        .get(i)
                        .is_some_and(|m| m.starts_with(['@', '%', '&']))
            })
            .collect();
        if !promotable.iter().any(|p| *p) {
            return None;
        }
        // Only a direct `@`-array source. The `$`-tagged deref'd shape and the
        // hash shapes keep the single-parameter routing; a multi-parameter loop
        // over them is rare and its chunk mapping is not the same one-for-one.
        let source = container_binding.filter(|s| s.starts_with('@'))?;
        let alias = match self.aliasable_source_array(code, source, items) {
            Some(arr) => ForElementAlias::ArrayIndex(source.to_string(), arr),
            None => self.shaped_leaf_alias(code, source, items),
        };
        let mut out = items.to_vec();
        let mut promoted_any = false;
        for (i, slot) in out.iter_mut().enumerate() {
            if !promotable[i % arity] {
                continue;
            }
            // A `Proxy` element mediates its own STORE; a cell bound around one
            // would take a plain write instead of calling it (§5 Q6).
            if matches!(slot.view(), ValueView::Proxy { .. }) {
                continue;
            }
            if let Some(cell) = self.for_element_alias(code, &alias, i) {
                *slot = cell;
                promoted_any = true;
            }
        }
        promoted_any.then_some(out)
    }

    /// The element container this iteration's binding should alias, or `None`
    /// when nothing can be promoted — the source stopped being an aliasable
    /// container, the index/key is gone (a body that shrank the source out from
    /// under the loop), or the key was never there. The caller then keeps the
    /// plain value bind *and* the writeback that bind depends on: retiring the
    /// writeback per **loop** rather than per **iteration** silently drops such
    /// an iteration's write.
    ///
    /// A direct `@` source is the array resolved at loop entry: a body that
    /// rebinds the variable (`@a := @b`) does not redirect the remaining
    /// iterations, as in rakudo (#22125).
    ///
    /// Promotion is idempotent — `array_slot_ref`/`hash_slot_ref` return an
    /// existing cell rather than allocating a second one — so re-looping the
    /// same container costs nothing after the first pass.
    pub(super) fn for_element_alias(
        &mut self,
        code: &CompiledCode,
        plan: &ForElementAlias,
        idx: usize,
    ) -> Option<Value> {
        match plan {
            ForElementAlias::None => None,
            ForElementAlias::ArrayIndex(source, arr) => {
                // The aliasability probe and the slot promotion read and write
                // the live node (ADR-0068, #13016); both are leaves.
                let _structure =
                    crate::value::container_lock::ContainerStructGuard::acquire_for(None, arr);
                if !array_is_aliasable(arr, Some(idx)) {
                    return None;
                }
                Some(name_element_owner(loop_slot_ref(arr, idx)?, source))
            }
            ForElementAlias::ArrayValue(arr) => Self::for_alias_array_element(arr, idx),
            ForElementAlias::ShapedLeaf(source, arr) => {
                let cell = crate::value::shaped_array::shaped_array_leaf_cell(arr, idx)?;
                Some(name_element_owner(cell, source))
            }
            ForElementAlias::ScalarVar(source, slot) => {
                // The frame's slot of `$!s` is a copy: the attribute's Scalar
                // is on `self` (#24488).
                if let Some(attr) = source.strip_prefix('!') {
                    return self.try_promote_attr_container_named(code, attr);
                }
                self.scalar_var_container(source, *slot)
            }
            ForElementAlias::HashValue(source, keys) => {
                let key = keys.get(idx)?;
                let hash = self.loop_source_aggregate(code, source)?.deref_container();
                if !hash_is_aliasable(&hash) {
                    return None;
                }
                // Only an EXISTING key is an element container. `hash_slot_ref`
                // hands back a lazy `HashEntryRef` token for a missing one,
                // which is a path, not an alias — and this loop's key came from
                // the map, so a miss means the body deleted it.
                hash.hash_get_str(key)?;
                Some(name_element_owner(hash.hash_slot_ref(key, true)?, source))
            }
        }
    }

    /// The shared `ContainerRef` cell a `$`-scalar loop source binds through,
    /// promoting the variable to one if it is not already.
    ///
    /// The freshly minted cell inherits the variable's declared `of`-type, the
    /// same rule the `:=` bind promotion applies (ADR-0042: the constraint
    /// belongs to the container, not to a name) -- from here on the cell is what
    /// every write to either the loop parameter or the variable reaches, so a
    /// name-keyed check would never run again. Its `is default(...)` travels
    /// the same way, so a `Nil` stored through the parameter decays to it
    /// (#9831).
    fn scalar_var_container(&mut self, source: &str, slot: Option<u32>) -> Option<Value> {
        let bare = source.strip_prefix('$').unwrap_or(source);
        let raw = slot
            .and_then(|s| self.locals.get(s as usize).cloned())
            .filter(|v| !v.is_nil())
            .or_else(|| self.captured_scalar_container(bare))
            .or_else(|| self.get_env_with_main_alias(bare))?;
        if raw.is_container_ref() {
            return Some(Self::bound_container(raw));
        }
        let cell = crate::gc::Gc::new(crate::value::ContainerCell::new(raw));
        if let Some(ty) = self
            .running_baked_scalar_type(bare)
            .or_else(|| self.var_type_constraint(bare))
        {
            // The tag spells a scalar source without its sigil; the message
            // spells the variable the way the source does.
            let display = format!("${bare}");
            crate::value::register_container_constraint_named(&cell, &ty, &display);
        }
        self.register_container_cell_default_for_name(&cell, bare);
        let container = Value::container_ref(cell);
        crate::value::name_container_cell(&container, bare);
        // The variable IS the cell now, so a direct write to it and a write
        // through the loop parameter reach the same container.
        if let Some(s) = slot
            && let Some(dst) = self.locals.get_mut(s as usize)
        {
            *dst = container.clone();
        }
        self.set_env_with_main_alias(bare, container.clone());
        Some(container)
    }

    /// The backing `Array` value behind a `for` loop's tagged source, for both
    /// tag shapes the compiler emits:
    ///
    /// * `@a` — the array variable itself (also what `@a.list` tags).
    /// * `$s` — the SIGILED deref'd-container tag for `for @$s` / `for $s.list`,
    ///   where the loop iterates the *scalar's inner array*. A plain scalar
    ///   local is slot-only (never mirrored to `env`), so the slot is consulted
    ///   first and `env` covers globals and `:=`-bound cells; the scalar may
    ///   hold the array itemized (`Scalar(Array)`) or behind a cell, so both
    ///   wrappers are stripped.
    ///
    /// Returns the `Array` value itself (sharing its `Gc`), so a promotion
    /// through it lands in the container every holder observes.
    pub(super) fn resolve_for_source_array(
        &self,
        code: &CompiledCode,
        source: &str,
    ) -> Option<Value> {
        if let Some(bare) = source.strip_prefix('$') {
            let raw = self
                .find_local_slot(code, bare)
                .and_then(|s| self.locals.get(s))
                .filter(|v| !v.is_nil())
                .cloned()
                // A variable of the package body around the routine: the env
                // need not hold it, or holds another one of the name.
                .or_else(|| self.package_scope_lexical_in(code, bare))
                .or_else(|| self.get_env_with_main_alias(bare))?;
            return Some(raw.deref_container().into_descalarized());
        }
        Some(self.loop_source_aggregate(code, source)?.deref_container())
    }

    /// The aggregate the `@`/`%` source `name` of a loop stands for. An
    /// attribute (`@!a`, `%.h`) is on `self`: nothing puts it into the env.
    // Cost: O(1) for a variable; O(l) for an attribute, l = locals of the frame.
    pub(super) fn loop_source_aggregate(&self, code: &CompiledCode, name: &str) -> Option<Value> {
        if crate::value::attr_twigil_base(name).is_some()
            && let Some(held) = self
                .find_local_slot(code, name)
                .and_then(|slot| self.read_self_attr_cell_slot(code, slot))
                .or_else(|| self.read_self_attr_cell(name))
        {
            return Some(held);
        }
        self.get_env_with_main_alias(name)
    }

    /// Whether a `for` loop's tagged `%`-source is a real mutable `Hash`
    /// whose elements may be promoted.
    fn for_source_is_aliasable_hash(&self, code: &CompiledCode, source: &str) -> bool {
        self.loop_source_aggregate(code, source)
            .is_some_and(|raw| hash_is_aliasable(&raw.deref_container()))
    }

    /// The container of element `idx` of `arr`, a native reference or a shared cell,
    /// when `arr` is a real mutable `Array` a loop topic may alias; `None`
    /// otherwise. Shared by the bytecode loop (`ForElementAlias::ArrayValue`)
    /// and TRIR's `ForNext`.
    // Cost: O(1) -- one promotion of the slot, idempotent.
    pub(crate) fn for_alias_array_element(arr: &Value, idx: usize) -> Option<Value> {
        let _structure = crate::value::container_lock::ContainerStructGuard::acquire_for(None, arr);
        if !array_is_aliasable(arr, Some(idx)) {
            return None;
        }
        loop_slot_ref(arr, idx)
    }

    /// A `for` loop's `@`/`%` parameter carries the implicit `Positional` /
    /// `Associative` check a routine's does (`for 1, 2 -> @q {}` dies, #17866).
    /// An `@` parameter also takes what a routine's binds through
    /// `PositionalBindFailover` (a Seq, a lazy list).
    // Cost: O(1) for a built-in aggregate; a type walk for an object element.
    pub(super) fn check_loop_sigil_param(
        &mut self,
        name: &str,
        bound: &Value,
    ) -> Result<(), RuntimeError> {
        let (expected, ok) = if name.starts_with('@') {
            let ok = matches!(
                bound.view(),
                ValueView::Array(..) | ValueView::Seq(..) | ValueView::LazyList(..)
            ) || self.type_matches_value("Positional", bound)
                || self.type_matches_value("PositionalBindFailover", bound);
            ("Positional", ok)
        } else {
            let ok = matches!(bound.view(), ValueView::Hash(..))
                || self.type_matches_value("Associative", bound);
            ("Associative", ok)
        };
        if ok {
            return Ok(());
        }
        Err(self.typecheck_binding_parameter_failure(name, expected, bound))
    }
}

/// Tell a promoted element cell which container it belongs to, so an
/// element type-check failure blames `@a` rather than the bare `@` the
/// promotion primitive seeds (ADR-0036 slice 4). A no-op for an untyped
/// container, whose cell carries no constraint to name.
fn name_element_owner(item: Value, source: &str) -> Value {
    if let ValueView::ContainerRef(cell) = item.view() {
        crate::value::retag_element_owner(&cell, source);
    }
    item
}

/// Loop-entry guard: does this loop iterate the tagged source's elements
/// **one-for-one**, so that iteration position `idx` names element `idx`?
///
/// The source tag names a container, but it does not by itself prove that.
/// `for @a,` is the counter-example: a trailing comma builds a **one**-
/// element list whose single item is the whole `@a`, yet the tag still says
/// `@a`, so indexing by iteration position would alias `@a[0]` to a binding
/// that holds all of `@a` (`t/for-modifier-trailing-comma.t`). The old
/// writeback survived this only because its unchanged-value guard happened
/// to make it a no-op.
///
/// This is checked **once, before the body has run**, and deliberately not
/// per iteration: the item vector is a snapshot taken at loop entry, so once
/// the body has mutated an element the snapshot no longer matches it — and
/// that is exactly the case an alias must keep serving, not decline (rows
/// 04/21/38, where the body writes the source directly). A per-iteration
/// version of this test silently re-broke all three.
fn items_are_source_elements(items: &[Value], first_element: Option<Value>) -> bool {
    match (items.first(), first_element) {
        // An empty loop never binds anything, so the plan is moot; say yes
        // rather than special-casing the caller.
        (None, _) => true,
        (Some(first_item), Some(elem)) => {
            crate::vm::vm_loop_writeback::loop_var_unchanged(first_item, &elem)
        }
        (Some(_), None) => false,
    }
}

/// Whether the items that are element containers already are those of `source`,
/// each at its own place. `for @a.sort { @s.push: $_ }` hands out the cells of
/// `@a` in another order: its first item may well be `@a[0]`, and the item at
/// a later position is still not the element there. Such an item needs no
/// promotion, being the alias itself.
// Cost: O(n) pointer tests, n = items, O(1) when the first is a plain value.
fn items_are_cells_in_order(items: &[Value], source: &[Value]) -> bool {
    if !items.first().is_some_and(Value::is_container_ref) {
        return true;
    }
    items.iter().zip(source).all(|(item, elem)| {
        !item.is_container_ref() || crate::vm::vm_assign_targets::is_same_cell(item, elem)
    })
}

/// Shared shape test for the array entry points. `idx` additionally
/// requires that index to exist today.
///
/// The kind test is a **denial list**, not an allow list. `Shaped` is unable
/// to hand out an element container (a `Lazy` array hands out those of the
/// elements it has taken from its source), and an immutable
/// `List`/`ItemList` has no element containers to hand out (#10349:
/// promoting its items would turn raku's refusal into a silent write into
/// the List); every other kind is an ordinary `ArrayData` whose elements
/// promote normally. An allow list of `Array | List` looked equivalent and
/// was not: ADR-0040 stores an `Array` element *itemized*, so the very
/// common `for @m -> @row { for @row <-> $x { … } }` binds `@row` to an
/// `ItemArray`, which an allow list silently dropped back onto the
/// writeback — and that writeback rebuilds a fresh `ArrayData`, severing
/// `@row` from the `@m` element it was sharing (row 37).
fn array_kind_is_aliasable(data: &crate::value::ArrayData, kind: crate::value::ArrayKind) -> bool {
    if kind.is_immutable_list() || data.native_storage_node().is_some() {
        return false;
    }
    // A one-dimensional shaped array (`my @s[3]`, or a row of a
    // multi-dimensional one) keeps its elements in ordinary slots, which
    // `promotable_array_len` already hands out; a multi-dimensional one
    // keeps rows there instead.
    match &data.shape {
        None => !matches!(
            kind,
            crate::value::ArrayKind::Shaped | crate::value::ArrayKind::ItemShaped
        ),
        Some(shape) => shape.len() == 1,
    }
}

/// The cell of element `idx` of `array`, a loop's live source named `source`,
/// when the element is an ordinary one: `None` past the end, and for an element
/// the loop has to look at first (a type object, which may stand for a hole, a
/// `Proxy`, an entry not made yet, a bound value, a native element).
// Cost: O(1).
pub(super) fn live_element_cell(array: &Value, idx: usize, source: &str) -> Option<Value> {
    // The probes and the promotion read and write the live node (ADR-0068);
    // both are leaves.
    let _structure = crate::value::container_lock::ContainerStructGuard::acquire_for(None, array);
    let (items, kind) = array.as_array()?;
    let slot = items.get(idx)?;
    let ordinary = |v: &Value| {
        !(v.is_package_value()
            || v.is_proxy_value()
            || v.is_hash_entry_ref_value()
            || v.is_iteration_end())
    };
    if crate::value::readonly_cells_possible() && slot.is_immutable_element()
        || !ordinary(slot)
        || slot.is_container_ref() && !slot.with_deref(ordinary)
        || !array_kind_is_aliasable(&items, kind)
        || (items.value_type.as_deref())
            .is_some_and(|t| crate::runtime::native_pos_ref::NativeRefKind::of_element(t).is_some())
    {
        return None;
    }
    Some(name_element_owner(loop_slot_ref(array, idx)?, source))
}

fn array_is_aliasable(v: &Value, idx: Option<usize>) -> bool {
    match v.view() {
        ValueView::Array(data, kind) => {
            array_kind_is_aliasable(&data, kind) && idx.is_none_or(|i| i < data.len())
        }
        _ => false,
    }
}

/// A real mutable `Hash`. An immutable `Map` is excluded: its elements are
/// not assignable, so promoting one would offer an alias that must not
/// exist (slice 5 owns turning that into a bind-time error).
fn hash_is_aliasable(v: &Value) -> bool {
    match v.view() {
        ValueView::Hash(data) => data.declared_type.as_deref() != Some("Map"),
        _ => false,
    }
}
