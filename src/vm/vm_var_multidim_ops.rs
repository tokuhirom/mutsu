use super::*;
use crate::runtime::element_nil_reset::StoredLeaf;
use crate::value::ValueMap;
use crate::vm::vm_comparison_ops::expand_range_to_list;

impl Interpreter {
    /// Bind one leaf of a shaped array while retaining its fixed dimensions.
    /// Returns `false` for an ordinary nested array, whose deep lvalue path
    /// owns the write.
    // Cost: O(d), d = dimensions in the shaped array.
    pub(super) fn bind_shaped_multidim_leaf(
        &mut self,
        code: &CompiledCode,
        var_name: &str,
        target_slot: Option<u32>,
        dims: &[Value],
        source: &Value,
        bind_cell: Option<&crate::gc::Gc<crate::value::ContainerCell>>,
    ) -> Result<bool, RuntimeError> {
        let target = self.subscripted_variable(code, var_name, target_slot);
        if crate::runtime::utils::shaped_array_shape(&target.deref_container()).is_none() {
            return Ok(false);
        }
        if let Some(refusal) =
            super::vm_shaped_bounds::slot_refusal(&target.deref_container(), true, dims.len())
        {
            return Err(refusal);
        }
        let indices = self.resolve_multidim_indices_for_assign(&target, dims)?;
        let value = bind_cell
            .map(|cell| Value::container_ref_bound_itemized(cell.clone()))
            .unwrap_or_else(|| Value::bound_element(source.deref_container()));
        self.mutate_named_container(
            code,
            var_name,
            target_slot,
            false,
            move |_slf, container| {
                crate::vm::vm_var_multidim_helpers::bind_array_multidim(container, &indices, value)
            },
        )?;
        self.stack.push(source.clone());
        Ok(true)
    }

    /// Multi-dimensional indexing: @a[$x;$y;$z]
    /// Stack: `[target, dim0, dim1, ..., dimN-1] → [result]`
    /// Pull the unread Seqs that `target[d1; d2; …]` reads below its first
    /// level (`[@a.map(&f), 1][*;0]`), which the pure walk cannot run.
    // Cost: O(1) per level under single indices; O(n) for a level of n
    // elements that a slice selects from; plus the pulls.
    fn pull_seqs_of_dims(&mut self, target: &Value, dims: &[Value]) -> Result<(), RuntimeError> {
        let [first, below @ ..] = dims else {
            return Ok(());
        };
        let pick = |items: &[Value]| match first.as_int() {
            Some(i) => usize::try_from(i)
                .ok()
                .and_then(|i| items.get(i))
                .cloned()
                .into_iter()
                .collect::<Vec<_>>(),
            None => items
                .iter()
                .filter(|item| {
                    item.with_deref(|item| item.holds_seq_body() || item.as_list_items().is_some())
                })
                .cloned()
                .collect(),
        };
        if below.is_empty() {
            return Ok(());
        }
        let picked = target.with_deref(|level| level.as_list_items().map(pick));
        // One element of a level is read no further than itself: a gather
        // there may be endless.
        let needed = below[0]
            .as_int()
            .and_then(|i| usize::try_from(i).ok())
            .map(|i| i + 1);
        for item in picked.into_iter().flatten() {
            let item = item.deref_container();
            match (needed, item.seq_body_of()) {
                (Some(needed), Some(body)) if body.needs_touch() => {
                    self.reify_seq_body_prefix(&body, needed)?
                }
                _ => self.pull_argument_seq(&item, true)?,
            }
            self.pull_seqs_of_dims(&item, below)?;
        }
        Ok(())
    }

    pub(crate) fn exec_multi_dim_index_op(
        &mut self,
        ndims: u32,
        is_positional: bool,
    ) -> Result<(), RuntimeError> {
        let ndims = ndims as usize;
        if is_positional && let Some(value) = self.multi_dim_plain_read(ndims) {
            self.stack.truncate(self.stack.len() - ndims - 1);
            self.stack.push(value);
            return Ok(());
        }
        let mut dims = Vec::with_capacity(ndims);
        for _ in 0..ndims {
            dims.push(self.stack.pop().unwrap_or(Value::NIL));
        }
        dims.reverse();
        let dims = expand_pipe_multidim_dims(dims);
        let target = self.stack.pop().unwrap_or(Value::NIL);
        // `multi_dim_index_read` walks the elements purely, so a not-yet-run
        // `.map`/`.grep` Seq (`SeqSource::MapGrep`) would present ADR-0034's
        // empty seed and `@a.map({ $_ })[*;*]` would answer nothing
        // (docs/adr/0058 §8.2's read-path family; `t/seq-multidim-flatten.t`).
        self.reify_map_grep_seq(&target)?;
        // A buffer is one dimension of numbers.
        let target = Self::buf_as_byte_items(&target.deref_container())
            .filter(|_| is_positional)
            .map_or(target, Value::array);

        // It gets the indices as they are written.
        if let Some(result) = self.try_user_multidim_subscript(&target, &dims, is_positional)? {
            self.stack.push(result);
            return Ok(());
        }
        let dims = self.multi_dim_subscript(dims, is_positional)?;
        let dims = self.dims_as_stored_keys(&target, dims, is_positional)?;

        if !is_positional && let Some(result) = self.keyless_multi_dim_read(&target, &dims) {
            self.stack.push(result);
            return Ok(());
        }

        // `Any:U.AT-POS` takes one index.
        if is_positional
            && let Some(name) = target.package_symbol()
            && !dims.iter().any(dim_is_multi)
        {
            return Err(crate::vm::vm_type_subscript::multi_dim_type_object_error(
                name,
                dims.len(),
            ));
        }

        // A role-punned Positional value is represented as a Mixin and does
        // not expose its storage to the ordinary array-walking reader.  Its
        // AT-POS method is the source of truth, including for a DataFrame-like
        // two-dimensional role, so expand slice dimensions into scalar
        // AT-POS calls before falling through to the container reader.
        // A user class (or a role's pun) with its own `AT-POS` is read the
        // same way: `r[1;2]` is `r.AT-POS(1, 2)` (Dan's `DataFrame`, #21477).
        if self.is_read_by_own_method(target.descalarize(), is_positional) {
            let result =
                self.multi_dim_subscript_by_own_method(target.descalarize(), &dims, is_positional)?;
            self.stack.push(result);
            return Ok(());
        }

        // A shaped hash (`my %h{Str;Int}`, #19283) is keyed by the whole key list.
        if !is_positional && let Some(value) = self.shaped_hash_subscript(&target, &dims)? {
            self.stack.push(value);
            return Ok(());
        }

        // For shaped arrays, check bounds before reading
        let is_shaped = crate::runtime::utils::is_shaped_array(&target);
        let dims = if is_shaped {
            let dims = open_last_dimension(&target, dims)?;
            self.shaped_subscript(&target, &dims)?;
            dims
        } else {
            crate::runtime::builtins_multidim_ops::refuse_open_dimension(&target, &dims)?;
            dims
        };

        let target = if is_positional {
            target
        } else {
            assoc_walk_level(target)
        };
        // `%h[0;0]`: a hash is a list of one below a positional subscript.
        let plain = target.deref_container();
        let entries = match plain.descalarize().view() {
            ValueView::Hash(map) if is_positional => Some(map.len()),
            _ => None,
        };
        if is_positional && dims.len() > 1 {
            self.read_rows_of_dims(&target, &dims)?;
            self.pull_seqs_of_dims(&target, &dims)?;
        }
        let mut result = if let Some(entries) = entries {
            let dims = hash_as_one_item(entries, &dims)?;
            if dims.is_empty() {
                Value::array(Vec::new())
            } else if let Some(answer) = scalar_level_read(&target, &dims) {
                answer
            } else {
                self.multi_dim_index_read(&Value::array(vec![plain]), &dims)?
            }
        } else {
            self.multi_dim_index_read(&target, &dims)?
        };
        if let Some(of) = missing_typed_element(&target, dims.len()) {
            result = fill_missing_leaves(result, dims.iter().any(dim_is_multi), &of);
        }
        if (result.is_nil()
            || matches!(result.view(), ValueView::Package(name) if name == crate::sym!("Any")))
            && let Some(hole) = crate::runtime::methods_jagged_array::jagged_hole(&target)
        {
            result = hole;
        }
        // Under 6.d and earlier an ASSOCIATIVE multi-dim subscript is a slice
        // even when every dimension is a single key: raku hands back a `List`
        // (`%h{1;2}` is `(5,)`, so `%h{1;2} + 3` is `4`, not `8`). 6.e drops
        // that wrapper and hands back the leaf itself. A dimension that is
        // already a slice produced the list either way.
        if assoc_multislice(is_positional)
            && ndims >= 2
            && walks_associative(&target)
            && !dims.iter().any(dim_is_multi)
        {
            // A leaf that never existed reads as the `Any` type object, which
            // is what the named-root spelling already produces (`my %h;
            // %h{1;2}` is `(Any,)`). The chain-rooted spelling reaches here
            // with a bare `Nil` because the whole intermediate is missing, not
            // just the leaf.
            if result.is_nil() {
                result = Value::package(crate::symbol::wk::any());
            }
            result = Value::array(vec![result]);
        }
        self.stack.push(result);
        Ok(())
    }

    /// A user `multi sub postcircumfix:<[; ]>` / `<{; }>` intercepts the
    /// multi-dim subscript operator for a matching object invocant, exactly as
    /// the single-index path consults `postcircumfix:<[ ]>` first
    /// (`exec_index_op_with_positional`). raku's operator takes the indices as
    /// one List: `postcircumfix:<[; ]>(\SELF, @indices)`.
    // Cost: O(c) candidate resolution, c = the operator's user candidates; plus the call.
    fn try_user_multidim_subscript(
        &mut self,
        target: &Value,
        dims: &[Value],
        is_positional: bool,
    ) -> Result<Option<Value>, RuntimeError> {
        // The CORE `postcircumfix:<[; ]>` routine drives this opcode with the
        // override suppressed, so a user candidate delegating to `&postcircumfix:<[; ]>`
        // cannot re-enter itself.
        if std::mem::take(&mut self.dispatch.skip_postcircumfix_overload) {
            return Ok(None);
        }
        if !matches!(
            target.view(),
            ValueView::Instance { .. } | ValueView::Mixin(..)
        ) {
            return Ok(None);
        }
        let op_name = if is_positional {
            "postcircumfix:<[; ]>"
        } else {
            "postcircumfix:<{; }>"
        };
        let args = vec![target.clone(), Value::array(dims.to_vec())];
        match self
            .resolve_function_with_types(op_name, &args)
            .ok()
            .flatten()
        {
            Some(def) => self.call_user_subscript(&def, args).map(Some),
            None => Ok(None),
        }
    }

    /// Multi-dimensional index as an lvalue (`:=` bind RHS / raw `\target` /
    /// `is rw` argument). Stack: [target, dim0, ..., dimN-1] → [ref|value].
    /// Produces a shared `ContainerRef` cell for the leaf when every dimension
    /// is a single scalar index; otherwise (slice dimensions) it falls back to
    /// the plain read value, which does not alias.
    // Cost: O(d + E), d = dimensions, E = selected leaves for a slice.
    pub(super) fn exec_multi_dim_index_bind_ref_op(
        &mut self,
        ndims: u32,
        is_positional: bool,
    ) -> Result<(), RuntimeError> {
        let ndims = ndims as usize;
        let mut dims = Vec::with_capacity(ndims);
        for _ in 0..ndims {
            dims.push(self.stack.pop().unwrap_or(Value::NIL));
        }
        dims.reverse();
        let target = self.stack.pop().unwrap_or(Value::NIL);
        // A 6.e hash slice over `*` (`%h{*;"b"}`) answers the values it found,
        // not their containers. A hash read by position is one item.
        let one_item = is_positional
            && matches!(
                target.deref_container().descalarize().view(),
                ValueView::Hash(..)
            );
        let values_only = (one_item || !is_positional && !assoc_multislice(is_positional))
            && dims
                .iter()
                .any(|dim| matches!(normalize_multidim_dim(dim).view(), ValueView::Whatever));
        if values_only || !may_hold_slots(&target) {
            self.stack.push(target);
            self.stack.extend(dims);
            return self.exec_multi_dim_index_op(ndims as u32, is_positional);
        }
        let dims = expand_pipe_multidim_dims(dims);
        // Call arguments compile to this opcode too, so the user operator
        // must be consulted here as on the rvalue path.
        // It gets the indices as they are written.
        if let Some(result) = self.try_user_multidim_subscript(&target, &dims, is_positional)? {
            self.stack.push(result);
            return Ok(());
        }
        let dims = self.multi_dim_subscript(dims, is_positional)?;
        let dims = self.dims_as_stored_keys(&target, dims, is_positional)?;
        // A shaped hash (#19283) reads the entry the key list names.
        if !is_positional && let Some(value) = self.shaped_hash_subscript(&target, &dims)? {
            self.stack.push(value);
            return Ok(());
        }
        self.shaped_subscript(&target, &dims)?;
        let assoc_scalar_slice = assoc_multislice(is_positional)
            && dims.len() >= 2
            && walks_associative(&target)
            && !dims.iter().any(dim_is_multi);

        // A role-punned positional object has no array storage for
        // `multi_dim_slot_ref` to descend into.  Ordinary rvalue indexing
        // already dispatches its AT-POS protocol method; call arguments use
        // this bind-capable opcode as well, even when the eventual parameter
        // is not writable, so they must retain the same value semantics.
        if self.is_read_by_own_method(target.descalarize(), is_positional) {
            let result =
                self.multi_dim_subscript_by_own_method(target.descalarize(), &dims, is_positional)?;
            self.stack.push(result);
            return Ok(());
        }

        if is_positional && dims.len() > 1 {
            self.read_rows_of_dims(&target, &dims)?;
            self.pull_seqs_of_dims(&target, &dims)?;
        }
        if let Some(slot) = self.multi_dim_slot_ref(&target, &dims)? {
            // The one-leaf list is a slice lvalue like any other: flagged at
            // its producer, as `bound_slice_array` flags the others.
            self.stack.push(if assoc_scalar_slice {
                Value::array(vec![slot.into_container_ref()]).with_bound_slice_flag()
            } else {
                slot
            });
            return Ok(());
        }
        // A subscript containing a slice dimension (`*`, an index list, or --
        // under 6.d and earlier -- a WhateverCode/block `Sub`) over ALREADY-
        // EXISTING leaves selects one or more leaves that read back as a List
        // rather than a bare scalar, even when it resolves to a single index
        // (`dim_is_read_slice` is the same rule the plain-read path uses, so a
        // call argument like `f(@m[*-1; 0])` agrees with the `say @m[*-1; 0]`
        // statement form, #8188). Promote each selected leaf to a shared
        // `ContainerRef` cell and hand back a plain list of those cells — the
        // array analogue of the `@slice := @array[1,2]` bound-slice (see
        // `array_slot_ref` / `slice_bind_indices`). A `\raw` / `is rw`
        // parameter bound to this list then distributes a `target = values`
        // assignment element-wise through the cells (see the sigilless
        // bound-slice write-through in the assign ops), while a read
        // decontainerizes each cell transparently. Missing leaves and hash
        // roots fall back to the plain (non-aliasing) read.
        let is_slice = dims.iter().any(dim_is_read_slice);
        if is_slice {
            let deref_target = match target.view() {
                ValueView::ContainerRef(cell) => cell.load(),
                ValueView::Scalar(inner) => inner.clone(),
                _ => target.clone(),
            };
            let mut cells = Vec::new();
            if self
                .collect_multi_dim_leaf_cells(&deref_target, &dims, &mut cells)
                .is_some()
            {
                self.stack.push(Value::bound_slice_array(cells));
                return Ok(());
            }
        } else if let Some(cell) = self.multi_dim_scalar_autoviv_cell(&target, &dims) {
            // All-scalar dims over a MISSING leaf: descend to the terminal
            // element and hand it back, so a `\raw` / `is rw` / `:=` bind can
            // write to a not-yet-existent leaf (`@a[0;0;3] = v`). An element
            // that already exists becomes a shared `ContainerRef` cell; a hole
            // — at the leaf or at any intermediate level — stays a deferred
            // `HashEntryRef` token carrying the rest of the path, exactly as
            // the single-index `:=` bind (`my $s := @a[5]`) does, so the bind
            // alone grows nothing and the eventual write walk-creates the
            // whole path. Restricted to holes by `array_index_is_hole` /
            // `array_slot_ref`, so a read-only use over an existing structure
            // is untouched.
            self.stack.push(cell);
            return Ok(());
        }
        let result = self.multi_dim_index_read(&target, &dims)?;
        self.stack.push(if assoc_scalar_slice {
            Value::array(vec![result])
        } else {
            result
        });
        Ok(())
    }

    /// Autovivifying all-scalar-dimension descent for `MultiDimIndexBindRef`.
    /// Walks each scalar index, creating any missing intermediate array level,
    /// and returns the terminal element promoted to a shared `ContainerRef`
    /// cell. Returns `None` if a dimension is non-numeric, or the descent meets a
    /// real (non-hole) scalar / hash where a further array index still needs to
    /// descend — the caller then falls back to a plain (non-aliasing) read.
    fn multi_dim_scalar_autoviv_cell(&mut self, target: &Value, dims: &[Value]) -> Option<Value> {
        if dims.is_empty() {
            return None;
        }
        let mut cur = match target.view() {
            ValueView::ContainerRef(cell) => cell.load(),
            ValueView::Scalar(inner) => inner.clone(),
            _ => target.clone(),
        };
        if !matches!(cur.view(), ValueView::Array(..)) {
            return None;
        }
        for (i, dim) in dims.iter().enumerate() {
            let terminal = i + 1 == dims.len();
            let resolved = self
                .resolve_whatever_code_index(dim, &cur)
                .unwrap_or_else(|| dim.clone());
            let idx = crate::vm::vm_var_multidim_helpers::index_to_usize(&resolved)?;
            if terminal {
                // A missing terminal leaf stays deferred until a write through
                // the bind. The normal token read and store paths supply its hole
                // value and materialize the path when needed.
                return leaf_slot(&cur, idx);
            }
            // A missing INTERMEDIATE level is deferred too: creating it here
            // would make the bind alone grow the array (`my @a;
            // my $x := @a[0;0;3]` must leave `@a` empty in raku). Hand back one
            // token carrying the whole remaining path instead — the eventual
            // write walk-creates every level, and a bind that is never written
            // leaves the source untouched.
            if array_index_is_hole(&cur, idx) {
                return deferred_multi_dim_token(
                    &cur,
                    crate::value::EntryStep::Index(idx),
                    &dims[i + 1..],
                );
            }
            cur = cur.ensure_array_child(idx)?;
            if !matches!(cur.view(), ValueView::Array(..)) {
                return None;
            }
        }
        None
    }

    /// Descend a nested array through the (possibly slice) dimensions, promoting
    /// every selected leaf to a shared `ContainerRef` cell and pushing the cells
    /// into `out` in row-major order. Returns `None` (caller falls back to a
    /// plain read) if any selected path is missing, out of bounds, or reaches a
    /// non-array where a further dimension still needs to descend — autovivifying
    /// a missing slot here would corrupt a read-only use of the same subscript.
    fn collect_multi_dim_leaf_cells(
        &mut self,
        cur: &Value,
        dims: &[Value],
        out: &mut Vec<Value>,
    ) -> Option<()> {
        if dims.is_empty() {
            return None;
        }
        // An unbounded-end range dimension (`1^..*`) expands against the
        // current level's length (normalize alone classifies it as an empty
        // slice, which would select nothing).
        let dim = if let ValueView::Array(items, ..) = cur.view()
            && let Some(indices) =
                crate::runtime::utils::expand_unbounded_range_dim(&dims[0], items.len())
        {
            Value::array(indices)
        } else {
            normalize_multidim_dim(&dims[0])
        };
        let rest = &dims[1..];
        let terminal = rest.is_empty();

        // Hash level: an explicit key, key list, or `*` selects entries by
        // name.  Hash iteration order is intentionally arbitrary, but the
        // selected cells remain individually addressable, so no positional
        // distribution is involved here.
        if matches!(cur.view(), ValueView::Hash(..)) {
            let keys: Vec<String> = match dim.view() {
                ValueView::Whatever => cur.with_deref(|value| match value.view() {
                    ValueView::Hash(map, ..) => map.keys().cloned().collect(),
                    _ => Vec::new(),
                }),
                ValueView::Array(idxs, ..) => idxs.iter().map(Value::hash_key_encode).collect(),
                _ => vec![Value::hash_key_encode(&dim)],
            };
            if keys.is_empty() && matches!(dim.view(), ValueView::Whatever) {
                return Some(());
            }
            for key in keys {
                if terminal {
                    // A missing key yields a `HashEntryRef` vivification token:
                    // in a cell it reads as the hole and stores as the entry,
                    // like an array's below.
                    let slot = cur.hash_slot_ref(&key, true)?;
                    out.push(if matches!(slot.view(), ValueView::HashEntryRef { .. }) {
                        slot.into_container_ref()
                    } else {
                        slot
                    });
                } else {
                    // As for a missing row of an array below.
                    if cur.with_deref(|value| match value.view() {
                        ValueView::Hash(map, ..) => map.get(&key).is_none_or(is_missing_level),
                        _ => false,
                    }) {
                        deferred_multi_dim_leaves(
                            cur,
                            crate::value::EntryStep::Key(key),
                            rest,
                            out,
                        )?;
                        continue;
                    }
                    let child = match cur.hash_slot_ref(&key, false)? {
                        v if matches!(v.view(), ValueView::ContainerRef(_)) => {
                            v.with_deref(|inner| inner.clone())
                        }
                        v => v,
                    };
                    if !matches!(child.view(), ValueView::Array(..) | ValueView::Hash(..)) {
                        return None;
                    }
                    self.collect_multi_dim_leaf_cells(&child, rest, out)?;
                }
            }
            return Some(());
        }

        let items_len = match cur.view() {
            ValueView::Array(items, ..) => items.len(),
            _ => return None,
        };

        // Resolve this dimension into the concrete list of integer indices it
        // selects against the CURRENT container.
        let indices: Vec<usize> = match dim.view() {
            ValueView::Whatever => (0..items_len).collect(),
            ValueView::Array(idxs, ..) => {
                let mut v = Vec::with_capacity(idxs.len());
                for it in idxs.iter() {
                    let resolved = self
                        .resolve_whatever_code_index(it, cur)
                        .unwrap_or_else(|| it.clone());
                    v.push(crate::vm::vm_var_multidim_helpers::index_to_usize(
                        &resolved,
                    )?);
                }
                v
            }
            _ => {
                let resolved = self
                    .resolve_whatever_code_index(&dim, cur)
                    .unwrap_or_else(|| dim.clone());
                vec![crate::vm::vm_var_multidim_helpers::index_to_usize(
                    &resolved,
                )?]
            }
        };

        // A `Whatever` (`*`) dimension only ever yields existing indices, so a
        // bare-slice read over an existing structure adds no elements. A missing
        // index reached through an EXPLICIT index (a list dim or the terminal
        // dim) autovivifies, matching the assignment semantics.
        for i in indices {
            if terminal {
                // Slice holders can carry deferred terminal tokens. Reads see
                // their hole value and the first write replaces each token with
                // its shared cell, so do not grow the source array here.
                let slot = leaf_slot(cur, i)?;
                out.push(if matches!(slot.view(), ValueView::HashEntryRef { .. }) {
                    slot.into_container_ref()
                } else {
                    slot
                });
            } else {
                // A row that is not there stays deferred, as in
                // `multi_dim_scalar_autoviv_cell`: reading the slice must not
                // grow the array, and a write through a leaf makes the row.
                if array_index_is_hole(cur, i) {
                    deferred_multi_dim_leaves(cur, crate::value::EntryStep::Index(i), rest, out)?;
                    continue;
                }
                if let ValueView::Array(items, ..) = cur.view()
                    && let Some(item) = items.get(i)
                    && self.is_leaf_of_zeros(item, rest)
                {
                    out.push(leaf_slot(cur, i)?);
                    continue;
                }
                let child = cur.ensure_array_child(i)?;
                self.collect_multi_dim_leaf_cells(&child, rest, out)?;
            }
        }
        Some(())
    }

    /// Whether the element `item` is itself what the dimensions `rest` name
    /// below it: one value that is no list is its own element 0 (`@a[1;0]`).
    // Cost: O(d), d = dimensions left; as `holds_one_item` when all are 0.
    fn is_leaf_of_zeros(&mut self, item: &Value, rest: &[Value]) -> bool {
        rest.iter().all(|dim| dim.as_int() == Some(0)) && {
            let held = item.deref_container();
            !held.is_proxy_value() && self.holds_one_item(&held)
        }
    }

    /// Descend a nested array/hash through all-scalar dimensions, promoting the
    /// leaf to a shared `ContainerRef` cell (autovivifying missing intermediate
    /// levels). Returns `None` (caller falls back to a plain read) when any
    /// dimension is a slice, or when a non-terminal level is a non-descendable
    /// scalar / not-yet-existent hash key.
    fn multi_dim_slot_ref(
        &mut self,
        target: &Value,
        dims: &[Value],
    ) -> Result<Option<Value>, RuntimeError> {
        if dims.is_empty() {
            return Ok(None);
        }
        // A slice dimension (`*`, a list, a range, or -- under 6.d and
        // earlier -- a WhateverCode/block `Sub`; `dim_is_read_slice`, #8188)
        // reads back as a List even when it selects only one leaf, so it
        // cannot collapse to a single bare cell here; the caller's
        // `is_slice` branch handles it instead.
        if dims.iter().any(dim_is_read_slice) {
            return Ok(None);
        }

        // Read through a `ContainerRef` / `Scalar` wrapper while keeping the
        // shared `Arc`, so in-place promotions land in the real container.
        let mut cur = match target.view() {
            ValueView::ContainerRef(cell) => cell.load(),
            ValueView::Scalar(inner) => inner.clone(),
            _ => target.clone(),
        };

        let is_positional = matches!(cur.view(), ValueView::Array(..));
        for (i, dim) in dims.iter().enumerate() {
            let terminal = i + 1 == dims.len();
            // A level of the other kind is no container to descend into.
            if matches!(cur.view(), ValueView::Array(..)) != is_positional {
                return Ok(None);
            }
            let resolved = self
                .resolve_whatever_code_index(dim, &cur)
                .unwrap_or_else(|| dim.clone());
            // Only descend a path that ALREADY exists. Autovivifying a missing
            // slot here is wrong: the same `@a[0;1;2]` expression is compiled as a
            // bind-ref for EVERY argument position, including read-only ones
            // (`is-deeply @a[0;1;2], ...`), so eagerly creating the slot would
            // corrupt a plain read. A missing leaf therefore falls back to a plain
            // read (the assignment to it is not aliased — a limitation pending a
            // deferred array-element ref, the array analogue of `HashEntryRef`).
            let next = match cur.view() {
                ValueView::Array(items, ..) => {
                    let Some(idx) = crate::vm::vm_var_multidim_helpers::index_to_usize(&resolved)
                    else {
                        return Ok(None);
                    };
                    if idx >= items.len() {
                        return Ok(None);
                    }
                    if !terminal && self.is_leaf_of_zeros(&items[idx], &dims[i + 1..]) {
                        return Ok(leaf_slot(&cur, idx));
                    }
                    let slot = if terminal {
                        leaf_slot(&cur, idx)
                    } else {
                        cur.array_slot_ref(idx, false)
                    };
                    match slot {
                        Some(v) => v,
                        None => return Ok(None),
                    }
                }
                ValueView::Hash(map, ..) => {
                    let mut key = Value::hash_key_encode(&resolved);
                    // An object hash files its entries by `.WHICH`.
                    if !map.contains_key(&key) {
                        let which = crate::runtime::utils::value_which_key(&resolved);
                        if map.contains_key(&which) {
                            key = which;
                        }
                    }
                    if !map.contains_key(&key) {
                        // Missing key: defer vivification with a deep-path
                        // `HashEntryRef` covering this and all remaining keys.
                        // A read resolves it to `Any` (`hash_entry_read`); the
                        // first write walk-creates the intermediate hashes
                        // (`hash_entry_terminal`), so `%h{$a;$b;$c} = v` through
                        // a `\target` / `is rw` bind autovivifies like raku.
                        // Every `;` dimension of this opcode is associative
                        // (the compiler emits `MultiDimIndexBindRef` for a
                        // subscript whose dims are all one shape), so all
                        // remaining steps are keys.
                        let mut path = vec![crate::value::EntryStep::Key(key)];
                        for d in &dims[i + 1..] {
                            path.push(crate::value::EntryStep::Key(Value::hash_key_encode(d)));
                        }
                        return Ok(Some(Value::hash_entry_ref(
                            crate::value::EntryRoot::Hash(map.clone()),
                            path,
                        )));
                    }
                    match cur.hash_slot_ref(&key, terminal) {
                        Some(v) => v,
                        None => return Ok(None),
                    }
                }
                _ => return Ok(None),
            };
            if terminal {
                return Ok(Some(next));
            }
            // Descend into the intermediate level (which already exists).
            cur = if let ValueView::ContainerRef(cell) = next.view() {
                let inner = cell.load();
                match inner.view() {
                    ValueView::Array(..) | ValueView::Hash(..) => {}
                    _ => return Ok(None),
                }
                inner
            } else if matches!(next.view(), ValueView::Array(..) | ValueView::Hash(..)) {
                next
            } else {
                return Ok(None);
            };
        }
        Ok(None)
    }

    /// Read the dimensions `rest` below a hash's value that is no hash: an
    /// object answers with its own `AT-KEY`, and any other value with a
    /// Failure. `None` for a value the general walk reads.
    // Cost: O(k) `AT-KEY` calls, k = keys of the first dimension, plus the
    // walk below their answers.
    fn object_level_read(
        &mut self,
        value: &Value,
        rest: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        let first = normalize_multidim_dim(rest.first()?);
        let object = value.deref_container().into_descalarized();
        if self.element_is_read_by_own_method(&object, false) {
            return Some(self.multi_dim_read_by_own_method(&object, rest, false));
        }
        let has_keys = match object.view() {
            ValueView::Set(..) | ValueView::Bag(..) | ValueView::Mix(..) => true,
            ValueView::Instance { .. } => self.step_accessor(&object, false).is_some(),
            _ => false,
        };
        if !has_keys && self.object_without_subscripts(&object) {
            return Some(Ok(not_associative_leaves(&object, rest)));
        }
        if !has_keys || matches!(first.view(), ValueView::Whatever | ValueView::Sub(..)) {
            return not_associative(value, rest).map(Ok);
        }
        let keys = match first.view() {
            ValueView::Array(keys, ..) => keys.to_vec(),
            _ => vec![first.clone()],
        };
        let mut answers = ValueMap::default();
        for key in keys {
            let name = Value::hash_key_encode(&key);
            match self.try_compiled_method_or_interpret(object.clone(), "AT-KEY", vec![key]) {
                Ok(answer) => answers.insert(name, answer),
                Err(error) => return Some(Err(error)),
            };
        }
        Some(self.multi_dim_hash_read(None, &answers, &first, &rest[1..]))
    }

    /// Read the dimensions `rest` below an array's element. A hash or a pair
    /// there is a list of one, like any value that is no array: `@a[0;0]` is the hash
    /// `@a[0]` and `@a[0;1]` is out of range.
    // Cost: that of `multi_dim_index_read`.
    fn multi_dim_element_read(
        &mut self,
        element: &Value,
        rest: &[Value],
    ) -> Result<Value, RuntimeError> {
        let is_associative = element.with_deref(|v| {
            matches!(
                v.descalarize().view(),
                ValueView::Hash(..) | ValueView::Pair(..) | ValueView::ValuePair(..)
            )
        });
        if rest.is_empty() || !is_associative {
            return self.multi_dim_index_read(element, rest);
        }
        if let Some(answer) = scalar_level_read(element, rest) {
            return Ok(answer);
        }
        let single = Value::array(vec![element.clone()]);
        self.multi_dim_index_read(&single, rest)
    }

    /// Read a value from a nested array using multi-dimensional indices.
    /// Each dimension can be:
    /// - A scalar (Int, Str, Num, Rat, WhateverCode) — index into that level
    /// - Whatever (*) — iterate all elements at that level
    /// - An array/list — iterate specified indices at that level
    pub(super) fn multi_dim_index_read(
        &mut self,
        target: &Value,
        dims: &[Value],
    ) -> Result<Value, RuntimeError> {
        if dims.is_empty() {
            // A plain (non-bind) read must decontainerize a leaf that
            // happens to be a `ContainerRef` cell -- e.g. an element some
            // unrelated earlier operation promoted for `:=`/raw-argument
            // aliasing (`MultiDimIndexBindRef`, a call argument's raw
            // `\target` binding, ...). Returning the cell itself here leaked
            // the reference into rvalue position: a subsequent
            // swap-via-slice-assignment on the SAME two leaves
            // (`@a[i;x,y] = @a[i;y,x]`) would read back a cell reference for
            // each side and, since that assignment writes *through* an
            // existing cell, cross-wire the two cells into a reference cycle
            // instead of swapping their contents (issue #8552). `into_deref`
            // is the same single-level unwrap chokepoint plain variable/array
            // reads already use (`GetLocal`/`GetGlobal`).
            return Ok(target.clone().into_deref());
        }
        // A nested role-punned Positional element (for example one
        // `DataSlice` inside the typed array returned by Dan's row selector)
        // is reached after the outer array dimension has been consumed.  It
        // still owns the remaining positional dimensions through AT-POS;
        // treating the Mixin as a scalar here loses that protocol and turns a
        // valid `rows[1;1]` into Nil.
        if self.element_is_read_by_own_method(target, true) {
            return self.multi_dim_read_by_own_method(target, dims, true);
        }
        // An intermediate level may be a `ContainerRef` element cell (Track B:
        // the celled atomic store boxes top-level elements; `:=` bindings can
        // nest cells anywhere). Read through it ONLY when the cell holds a
        // container — the remaining dimensions then land on the inner
        // array/hash/Seq/Pair. A cell holding a scalar must instead fall
        // through to the single-element-list wrap below, which returns the
        // CELL itself for index 0 — the raw `\target` / `is rw` aliasing of a
        // promoted leaf (`@a[0;0]` over `@a = [cell(9)]`) rides on that
        // identity. A `$`-itemized Seq/Range/... in a cell (`$set[DENSE] .=
        // sort: ...` stores one) is ALSO something a further dimension must
        // index into, not a leaf — recursing lets the checks below (Seq,
        // Scalar-unwrap) run on the unwrapped value (issue #8497).
        if target.is_container_ref() {
            let inner = target.deref_container();
            if matches!(
                inner.view(),
                ValueView::Array(..)
                    | ValueView::Hash(..)
                    | ValueView::Scalar(_)
                    | ValueView::Seq(..)
                    | ValueView::HyperSeq(..)
                    | ValueView::RaceSeq(..)
                    | ValueView::Pair(..)
                    | ValueView::ValuePair(..)
            ) {
                return self.multi_dim_index_read(&inner, dims);
            }
        }
        // A range or a buffer is a list of its elements.
        let plain = target.deref_container().into_descalarized();
        if (plain.is_range() || matches!(plain.view(), ValueView::Instance { .. }))
            && let Some(elements) = crate::vm::vm_multidim_level_read::list_as_level(&plain)
        {
            return self.multi_dim_index_read(&elements, dims);
        }
        // A `$`-itemized aggregate that isn't an Array/Hash/Slip (a Seq, a
        // Range, ...) is wrapped in a genuine `Scalar` container by
        // `Value::item()` (Array/Hash/Slip instead carry their itemization as
        // a same-repr flag, so they never reach this arm). Unwrap it and
        // recurse when the inner value is itself something a further
        // dimension can index into -- otherwise leave it for the
        // single-element-list wrap below, which is right for a Scalar around
        // a genuine leaf. Without this, `$sparse[DENSE; $i]` where
        // `$sparse[DENSE]` is `$(a-Seq)` returned the whole wrapper unchanged
        // for `$i == 0` and Nil for every other `$i` (issue #8497).
        if let ValueView::Scalar(inner) = target.view()
            && matches!(
                inner.view(),
                ValueView::Array(..)
                    | ValueView::Hash(..)
                    | ValueView::Seq(..)
                    | ValueView::HyperSeq(..)
                    | ValueView::RaceSeq(..)
                    | ValueView::Pair(..)
                    | ValueView::ValuePair(..)
            )
        {
            let inner = (*inner).clone();
            return self.multi_dim_index_read(&inner, dims);
        }
        // A Pair is associative under a further dimension: `%h{"k";"sub"}`
        // where `%h{"k"}` is a Pair indexes it by key. Reuse the hash-read
        // logic against a one-entry map so key / `*` / slice dims all work
        // (without this the Pair falls into the scalar-wrap below and the next
        // key is treated as a positional index, collapsing to Nil).
        let pair_map = match target.view() {
            ValueView::Pair(k, v) => Some((k.clone(), (*v).clone())),
            ValueView::ValuePair(k, v) => Some((k.to_string_value(), (*v).clone())),
            _ => None,
        };
        if let Some((key, value)) = pair_map {
            let mut m = ValueMap::default();
            m.insert(key, value);
            let dim = normalize_multidim_dim(&dims[0]);
            return self.multi_dim_hash_read(None, &m, &dim, &dims[1..]);
        }
        // A Seq is positional too: `.map({...})[*;*]` must flatten the mapped
        // rows, not treat the whole Seq as one scalar element (Cro's HTTP/2
        // cookie unpacking does exactly this).
        if let ValueView::Seq(items) | ValueView::HyperSeq(items) | ValueView::RaceSeq(items) =
            target.view()
        {
            let arr = Value::array(items.to_vec());
            return self.multi_dim_index_read(&arr, dims);
        }
        // A Match is Positional over its capture list: `$/[*;*]` walks the
        // captures of `$/` and then those of each capture (a quantified
        // `(...)*` capture is an Array of Matches), not `$/` as one scalar.
        if let Some(list) = target.match_list() {
            return self.multi_dim_index_read(&list, dims);
        }
        // A non-positional value behaves as a single-element list when
        // subscripted in a further dimension: in `(10,20,30)[1,2;0]` each
        // selected scalar is indexed by the trailing `0`, and `20[0]` is `20`
        // (raku treats a scalar as a 1-element list under subscript). Without
        // this, deeper dimensions on scalar leaves would all collapse to Nil.
        if !matches!(target.view(), ValueView::Array(..) | ValueView::Hash(..)) {
            if let Some(answer) = scalar_level_read(target, dims) {
                return Ok(answer);
            }
            let single = Value::array(vec![target.clone()]);
            return self.multi_dim_index_read(&single, dims);
        }
        // An unbounded-end range dimension (`1^..*`, `1..Inf`) selects "from
        // start to the end of this axis" — expand it against the current
        // level's length (the target-blind normalize below cannot know it).
        let dim = if let ValueView::Array(items, ..) = target.view()
            && let Some(indices) =
                crate::runtime::utils::expand_unbounded_range_dim(&dims[0], items.len())
        {
            Value::array(indices)
        } else {
            normalize_multidim_dim(&dims[0])
        };
        let dim = &dim;
        let rest = &dims[1..];

        // Hash targets index by key (string), recursing into the nested value
        // for the remaining dimensions: `%h{"a";"b";"c"}`.
        if let ValueView::Hash(map, ..) = target.view() {
            return self.multi_dim_hash_read(Some(target), &map, dim, rest);
        }

        match dim.view() {
            ValueView::Whatever => {
                // Iterate all elements at this level
                let Some(items) = crate::vm::vm_multidim_level_read::multidim_level_items(target)
                else {
                    return Ok(Value::NIL);
                };
                let has_more_multi = rest.iter().any(|v| {
                    matches!(
                        normalize_multidim_dim(v).view(),
                        // A block dimension (`{0,1}`) may resolve to a list of
                        // indices, so it too can produce a flattenable slice.
                        crate::value::ValueView::Whatever
                            | crate::value::ValueView::Array(..)
                            | crate::value::ValueView::Sub(..)
                    )
                });
                let mut out = Vec::with_capacity(items.len());
                for item in items.iter() {
                    let result = self.multi_dim_element_read(item, rest)?;
                    if has_more_multi {
                        // Flatten intermediate array results from deeper * or list dims
                        if let ValueView::Array(inner, ..) = result.view() {
                            out.extend(inner.iter().cloned());
                        } else {
                            out.push(result);
                        }
                    } else {
                        out.push(result);
                    }
                }
                Ok(Value::array(out))
            }
            ValueView::Array(indices, ..) => {
                // Multiple indices at this dimension level
                if !matches!(target.view(), ValueView::Array(..)) {
                    return Ok(Value::NIL);
                }
                let has_more_multi = rest.iter().any(|v| {
                    matches!(
                        normalize_multidim_dim(v).view(),
                        // A block dimension (`{0,1}`) may resolve to a list of
                        // indices, so it too can produce a flattenable slice.
                        crate::value::ValueView::Whatever
                            | crate::value::ValueView::Array(..)
                            | crate::value::ValueView::Sub(..)
                    )
                });
                let mut out = Vec::with_capacity(indices.len());
                for idx in indices.iter() {
                    // `@a[0, *-1; 0]`: an element counts from the end of this
                    // level, as a lone `*-1` does.
                    let resolved = self.resolve_whatever_code_index(idx, target);
                    let idx = resolved.as_ref().unwrap_or(idx);
                    let level =
                        crate::vm::vm_var_multidim_helpers::index_to_usize(idx).and_then(|i| {
                            crate::vm::vm_multidim_level_read::multidim_level_elem(target, i)
                        });
                    let result = if let Some(level) = level {
                        if let Some(elem) = level.elem {
                            self.multi_dim_element_read(&elem, rest)?
                        } else if level.is_real {
                            // A missing slot of a real Array reads as its
                            // element default, Any (indexing further into the
                            // Any type object stays Any, matching raku).
                            self.missing_row_read(rest)
                        } else {
                            self.multi_dim_index_read(&Value::NIL, rest)?
                        }
                    } else {
                        negative_index_read(idx, resolved.is_some())
                    };
                    if has_more_multi {
                        if let ValueView::Array(inner, ..) = result.view() {
                            out.extend(inner.iter().cloned());
                        } else {
                            out.push(result);
                        }
                    } else {
                        out.push(result);
                    }
                }
                Ok(Value::array(out))
            }
            _ => {
                // Scalar index — resolve WhateverCode / block first. Under
                // 6.d and earlier, a WhateverCode/block dimension (`Sub`) is
                // a slice dimension even when it resolves to a single index:
                // rakudo hands back a one-element List for it (`@m[*-1; 0]`
                // is `(4)`, not `4`). 6.e reclassifies it as a plain scalar
                // index instead (`roast/S32-array/multislice-6e.t`), the
                // same exception `assoc_multislice` already carves out for
                // an associative subscript. A plain scalar dimension (Int, a
                // numeric-coercible Str/Rat/Num) stays single-element in
                // every version.
                let wraps_as_slice = dim_is_read_slice(dim);
                // Whether a REMAINING dimension also wraps its own result --
                // if so, the recursive read below already comes back as an
                // Array, and wrapping it again here would double-nest instead
                // of producing one flat slice (mirrors the `has_more_multi`
                // flatten the Whatever/Array-dimension branches above use).
                let has_more_multi = wraps_as_slice && rest.iter().any(dim_is_read_slice);
                let resolved = self.resolve_whatever_code_index(dim, target);
                // A block subscript may return a Range or a list of indices
                // (e.g. `{0,1}` returns the List `(0,1)`). Re-dispatch such a
                // result as a slice dimension instead of a single scalar index.
                if let Some(r) = &resolved {
                    let norm = normalize_multidim_dim(r);
                    if norm.as_list_items().is_some() {
                        let mut new_dims = Vec::with_capacity(rest.len() + 1);
                        new_dims.push(norm);
                        new_dims.extend_from_slice(rest);
                        return self.multi_dim_index_read(target, &new_dims);
                    }
                }
                let idx = resolved.as_ref().unwrap_or(dim);
                let scalar =
                    if let Some(i) = crate::vm::vm_var_multidim_helpers::index_to_usize(idx) {
                        let Some(level) =
                            crate::vm::vm_multidim_level_read::multidim_level_elem(target, i)
                        else {
                            return Ok(Value::NIL);
                        };
                        if let Some(elem) = level.elem {
                            self.multi_dim_element_read(&elem, rest)?
                        } else if level.is_real {
                            // Out of bounds on a real Array: the element default
                            // (Any), like a single-dim OOB read; a List stays Nil.
                            self.missing_scalar_row_read(rest)
                        } else {
                            // Out of bounds — return Nil for scalar index
                            Value::NIL
                        }
                    } else {
                        // Non-numeric index (e.g., string "0")
                        let i = idx.to_string_value().parse::<usize>().ok();
                        if let Some(i) = i {
                            let Some(level) =
                                crate::vm::vm_multidim_level_read::multidim_level_elem(target, i)
                            else {
                                return Ok(Value::NIL);
                            };
                            if let Some(elem) = level.elem {
                                self.multi_dim_element_read(&elem, rest)?
                            } else if level.is_real {
                                self.missing_scalar_row_read(rest)
                            } else {
                                Value::NIL
                            }
                        } else {
                            negative_index_read(idx, resolved.is_some())
                        }
                    };
                Ok(if wraps_as_slice {
                    if has_more_multi && let ValueView::Array(inner, ..) = scalar.view() {
                        Value::array(inner.to_vec())
                    } else {
                        Value::array(vec![scalar])
                    }
                } else {
                    scalar
                })
            }
        }
    }

    /// [`Self::missing_row_read`] below a single index: before a list or `*`
    /// asks for a slice, 6.e reads a block as one more single index.
    // Cost: O(E + d), E = selected leaves, d = dimensions; plus the blocks.
    fn missing_scalar_row_read(&mut self, rest: &[Value]) -> Value {
        if rest.iter().any(dim_is_read_slice) {
            self.missing_row_read(rest)
        } else {
            missing_multi_dim_read(rest, true)
        }
    }

    /// What the dimensions `rest` read below a row that is not there. A block
    /// among them is asked with 1, the `.elems` of a missing element, and may
    /// name several indices.
    // Cost: O(E + d), E = selected leaves, d = dimensions; plus the blocks.
    fn missing_row_read(&mut self, rest: &[Value]) -> Value {
        if !rest
            .iter()
            .any(|dim| matches!(dim.view(), ValueView::Sub(..)))
        {
            return missing_multi_dim_read(rest, true);
        }
        let dims: Vec<Value> = rest
            .iter()
            .map(|dim| {
                let index = self.eval_whatever_code_index(dim, 1);
                // Before 6.e a block is a slice, also of a single index.
                match index {
                    Some(index)
                        if dim_is_read_slice(dim)
                            && normalize_multidim_dim(&index).as_list_items().is_none() =>
                    {
                        Value::array(vec![index])
                    }
                    Some(index) => index,
                    None => dim.clone(),
                }
            })
            .collect();
        missing_multi_dim_read(&dims, true)
    }

    fn multi_dim_hash_read(
        &mut self,
        owner: Option<&Value>,
        map: &ValueMap,
        dim: &Value,
        rest: &[Value],
    ) -> Result<Value, RuntimeError> {
        // Look up one key and recurse into the nested value for `rest`.
        // A missing key reads as the `Any` type object (raku hash semantics),
        // and short-circuits any remaining dimensions.
        let read_key =
            |this: &mut Self, key: &Value, rest: &[Value]| -> Result<Value, RuntimeError> {
                // An object hash (`%h{Str:D; ...}`) stores its first-dimension
                // keys by `.WHICH`, so fall back to that spelling.
                let found =
                    crate::vm::vm_multidim_level_read::multidim_hash_lookup(owner, map, key);
                match found {
                    Some(v) => {
                        // Decontainerize a Scalar-wrapped nested value before recursing.
                        let inner = match v.view() {
                            ValueView::Scalar(b) => b.clone(),
                            _ => v.clone(),
                        };
                        let inner = if rest.is_empty() {
                            inner
                        } else {
                            assoc_walk_level(inner)
                        };
                        if let Some(answer) = this.object_level_read(&inner, rest) {
                            return answer;
                        }
                        this.multi_dim_index_read(&inner, rest)
                    }
                    None => Ok(missing_multi_dim_read(rest, false)),
                }
            };

        match dim.view() {
            // `*` — all values at this level.
            ValueView::Whatever => {
                let has_more_multi = rest.iter().any(|v| {
                    matches!(
                        normalize_multidim_dim(v).view(),
                        // A block dimension (`{0,1}`) may resolve to a list of
                        // indices, so it too can produce a flattenable slice.
                        crate::value::ValueView::Whatever
                            | crate::value::ValueView::Array(..)
                            | crate::value::ValueView::Sub(..)
                    )
                });
                let mut out = Vec::with_capacity(map.len());
                for v in crate::vm::vm_multidim_level_read::multidim_hash_values(owner, map) {
                    let inner = match v.view() {
                        ValueView::Scalar(b) => b.clone(),
                        _ => v.clone(),
                    };
                    let inner = if rest.is_empty() {
                        inner
                    } else {
                        assoc_walk_level(inner)
                    };
                    let result = match self.object_level_read(&inner, rest) {
                        Some(answer) => answer?,
                        None => self.multi_dim_index_read(&inner, rest)?,
                    };
                    if has_more_multi && let ValueView::Array(items, ..) = result.view() {
                        out.extend(items.iter().cloned());
                    } else {
                        out.push(result);
                    }
                }
                Ok(Value::array(out))
            }
            // A list of keys — slice.
            ValueView::Array(keys, ..) => {
                let has_more_multi = rest.iter().any(|v| {
                    matches!(
                        normalize_multidim_dim(v).view(),
                        // A block dimension (`{0,1}`) may resolve to a list of
                        // indices, so it too can produce a flattenable slice.
                        crate::value::ValueView::Whatever
                            | crate::value::ValueView::Array(..)
                            | crate::value::ValueView::Sub(..)
                    )
                });
                let mut out = Vec::with_capacity(keys.len());
                for key in keys.iter() {
                    let result = read_key(self, key, rest)?;
                    if has_more_multi && let ValueView::Array(items, ..) = result.view() {
                        out.extend(items.iter().cloned());
                    } else {
                        out.push(result);
                    }
                }
                Ok(Value::array(out))
            }
            // A single key.
            _ => read_key(self, dim, rest),
        }
    }

    /// Resolve WhateverCode (e.g., *-1) or numeric coercion for a dimension index.
    fn resolve_whatever_code_index(&mut self, dim: &Value, target: &Value) -> Option<Value> {
        let len = match target.view() {
            ValueView::Array(items, ..) => items.len() as i64,
            _ if matches!(dim.view(), ValueView::Sub(_)) => {
                self.user_at_pos_elems(target).unwrap_or(0)
            }
            _ => 0,
        };
        if let Some(resolved) = self.eval_whatever_code_index(dim, len) {
            return Some(resolved);
        }
        if let ValueView::Rat(n, d) = dim.view() {
            return Some(Value::int(n / d));
        }
        if let ValueView::Num(f) = dim.view() {
            return Some(Value::int(f as i64));
        }
        if let ValueView::Str(s) = dim.view()
            && let Ok(i) = s.parse::<i64>()
        {
            return Some(Value::int(i));
        }
        None
    }

    /// Multi-dimensional index assignment with named target.
    /// Stack: [value, dim0, dim1, ..., dimN-1]
    // Cost: O(d + E), d = dimensions, E = selected leaves for a slice assignment.
    pub(super) fn exec_multi_dim_index_assign_op(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
        target_slot: Option<u32>,
        ndims: u32,
        is_positional: bool,
    ) -> Result<(), RuntimeError> {
        let ndims = ndims as usize;
        let mut dims = Vec::with_capacity(ndims);
        for _ in 0..ndims {
            dims.push(self.stack.pop().unwrap_or(Value::NIL));
        }
        dims.reverse();
        let dims = self.multi_dim_subscript(dims, is_positional)?;
        let value = self.stack.pop().unwrap_or(Value::NIL);
        let var_name = crate::vm::vm_value_helpers::const_str(code, name_idx).to_string();
        let dims = if !is_positional && dims.iter().any(Self::index_runs_str) {
            let root = self.subscripted_variable(code, &var_name, target_slot);
            self.dims_as_stored_keys(&root, dims, is_positional)?
        } else {
            dims
        };
        // `%h{'a';1}` of a shaped hash names one entry (#19283).
        let shaped_hash = !is_positional
            && self
                .subscripted_variable(code, &var_name, target_slot)
                .with_deref(crate::value::shaped_hash::shaped_hash_dims)
                .is_some();
        let shaped_hash_entry = shaped_hash && !dims.iter().any(dim_is_multi);
        let is_slice_assignment = !shaped_hash_entry && is_multi_dim_slice(&dims, is_positional);
        let one_element = slice_of_one_element(&dims, is_positional);
        let value = self.multi_dim_rhs(value, is_slice_assignment, one_element)?;

        // `$c[0;1] = 5` on a Capture stores below the argument `$c[0]`.
        if let [first, rest @ ..] = dims.as_slice()
            && !rest.is_empty()
            && let Some(mut argument) = Self::captured_element_reference(
                &self.subscripted_variable(code, &var_name, target_slot),
                first,
                is_positional,
            )
        {
            let mut assigned = Vec::new();
            self.multi_dim_assign(
                &mut argument,
                rest,
                value.clone(),
                is_positional,
                &mut assigned,
            )?;
            self.stack.push(multi_dim_stored(
                is_slice_assignment,
                one_element,
                assigned,
                value,
            ));
            return Ok(());
        }

        // Resolve WhateverCode indices for the bound-index check and the shaped
        // path. The non-shaped assignment uses the RAW `dims` instead, because
        // it resolves each dimension against the actual nested container as it
        // descends (a flat pre-pass mis-resolves a deeper `*`/slice — it would
        // use the outermost length, not the inner container's).
        let target_val = self.subscripted_variable(code, &var_name, target_slot);
        // The shape lives on the array itself (`ArrayData.shape`), so a
        // `:=`-bound shaped array carries it too (ADR-0097).
        // Read through a capture cell: an escaping closure's `@a[3;3]` is a
        // shared `ContainerRef`, which `mutate_named_container` below writes
        // through -- the bounds check has to see the same array (#9488).
        let is_shaped = crate::runtime::utils::is_shaped_array(&target_val.deref_container());
        let protocol = if is_positional {
            "ASSIGN-POS"
        } else {
            "ASSIGN-KEY"
        };
        if let Some(stored) =
            self.multi_dim_store_by_own_method(&target_val, &dims, &value, is_positional)?
        {
            self.stack.push(stored);
            return Ok(());
        }
        if is_positional
            && !is_slice_assignment
            && !var_name.starts_with(['@', '%'])
            && self.dims_name_the_one_item(&target_val, &dims)?
        {
            return self.store_index_zero_into_var(code, name_idx, target_slot, 0, value);
        }
        let storage = self.storage_behind_subscript(&target_val, is_positional, protocol);
        let into_storage = storage.is_some();
        let target_val = storage.unwrap_or(target_val);
        if is_positional {
            self.read_rows_of_dims(&target_val, &dims)?;
        }
        let resolved_dims = self.resolve_multidim_indices_for_assign(&target_val, &dims)?;

        // A slot a multi-index `BIND-POS` bound to a bare value holds a
        // read-only cell (`Value::bound_element`, #10984). Rakudo reports a
        // shaped array's as `X::Assignment::RO`, a nested one's as X::AdHoc.
        if crate::value::readonly_cells_possible()
            && let Some(bound) = crate::vm::vm_var_index_tracking::multidim_readonly_slot(
                &target_val,
                &resolved_dims,
            )
        {
            return Err(if is_shaped {
                RuntimeError::assignment_ro_typename(
                    crate::runtime::utils::value_type_name(&bound),
                    &bound.to_string_value(),
                )
            } else {
                RuntimeError::immutable_value()
            });
        }

        if is_shaped {
            let array = target_val.deref_container();
            if super::vm_shaped_bounds::is_native_array(&array)
                && let Some(shape) = crate::runtime::utils::shaped_array_shape(&array)
                && dims.len() > shape.len()
                && let Some(refusal) = super::vm_shaped_bounds::dimension_refusal(
                    "assign to",
                    &shape,
                    true,
                    dims.len(),
                )
            {
                return Err(refusal);
            }
            self.shaped_subscript(&array, &dims)?;
            self.shaped_store_type_check(&target_val, &value, &dims, is_positional)?;
        }
        let assign_value = value.clone();
        if !is_shaped && !shaped_hash {
            let leaf_value = (!is_slice_assignment).then_some(&value);
            self.multi_dim_store_type_check(
                &target_val,
                &var_name,
                &dims,
                leaf_value,
                is_positional,
            )?;
        }
        let mut assigned_values = Vec::new();
        let assigned_values_ref = &mut assigned_values;
        if into_storage {
            // The elements of an `is Array` / `is Hash` instance: `target_val`
            // is a handle on its storage, which the store writes in place.
            let mut container = target_val;
            self.multi_dim_assign(
                &mut container,
                &dims,
                assign_value,
                is_positional,
                assigned_values_ref,
            )?;
            self.stack.push(multi_dim_stored(
                is_slice_assignment,
                one_element,
                assigned_values,
                value,
            ));
            return Ok(());
        }
        self.mutate_named_container(
            code,
            &var_name,
            target_slot,
            !is_shaped,
            move |slf, container| {
                if is_shaped && is_slice_assignment {
                    let values = assign_value.as_list_items().unwrap_or_default().to_vec();
                    crate::vm::vm_var_multidim_helpers::assign_shaped_slice(
                        slf,
                        container,
                        &resolved_dims,
                        &values,
                        assigned_values_ref,
                    )
                } else if is_shaped {
                    // For shaped arrays, use bounds-checked assignment
                    let assign_value =
                        slf.shaped_leaf_value(container, assign_value, assigned_values_ref)?;
                    crate::vm::vm_var_multidim_helpers::assign_array_multidim(
                        container,
                        &resolved_dims,
                        assign_value,
                    )
                } else if shaped_hash && is_slice_assignment {
                    let values = assign_value.as_list_items().unwrap_or_default().to_vec();
                    let keys = dims.iter().map(normalize_multidim_dim).collect::<Vec<_>>();
                    slf.shaped_hash_store_slice(container, &keys, values, assigned_values_ref)
                } else if !is_positional
                    && !dims.iter().any(dim_is_multi)
                    && slf.shaped_hash_store(container, &dims, assign_value.clone())?
                {
                    Ok(())
                } else {
                    let assign_value =
                        slf.jagged_native_value(container, assign_value, is_slice_assignment)?;
                    slf.prepare_jagged_write(container, &resolved_dims, Some(&assign_value))?;
                    slf.multi_dim_assign(
                        container,
                        &dims,
                        assign_value,
                        is_positional,
                        assigned_values_ref,
                    )
                }
            },
        )?;

        self.stack.push(multi_dim_stored(
            is_slice_assignment,
            one_element,
            assigned_values,
            value,
        ));
        Ok(())
    }

    /// The read of a shaped hash's multi-dimensional subscript; `None` when
    /// `target` is not a shaped hash.
    // Cost: O(d) for one entry, d = dimensions; a slice costs what
    // `shaped_hash_slice_op` does.
    fn shaped_hash_subscript(
        &mut self,
        target: &Value,
        dims: &[Value],
    ) -> Result<Option<Value>, RuntimeError> {
        if dims.iter().any(dim_is_multi) {
            let keys = dims.iter().map(normalize_multidim_dim).collect::<Vec<_>>();
            self.shaped_hash_slice_op(
                target,
                &keys,
                crate::runtime::methods_shaped_hash::PrefixOp::Read(""),
            )
        } else {
            self.shaped_hash_read(target, dims)
        }
    }

    /// Mutate the container held by `var_name` in place, then write the result
    /// back to every store that holds it.
    ///
    /// The mutation runs against an owned copy rather than a `&mut` into env,
    /// because the assignment needs `&mut self` (WhateverCode dimensions call
    /// back into the interpreter).
    ///
    /// When the variable is bound to a shared container cell — e.g. it was
    /// assigned by a sub/closure that captured the outer variable, leaving a
    /// `ContainerRef` in both env and locals — the write goes THROUGH the cell,
    /// so it is visible to every holder; mutating the env snapshot would only
    /// touch a copy and silently drop the write.
    ///
    /// `itemize_undef_root`: a container this assignment had to autovivify into
    /// a `$` scalar is held by a Scalar container, so it itemizes — the same
    /// rule the single-subscript autoviv applies (`fresh_autoviv_container`).
    /// A sigil already constrains `@x` / `%h`, which never itemize.
    pub(super) fn mutate_named_container(
        &mut self,
        code: &CompiledCode,
        var_name: &str,
        target_slot: Option<u32>,
        itemize_undef_root: bool,
        f: impl FnOnce(&mut Self, &mut Value) -> Result<(), RuntimeError>,
    ) -> Result<(), RuntimeError> {
        let old_type_info = self
            .env()
            .get(var_name)
            .cloned()
            .and_then(|v| self.types.container_type_metadata(&v));

        let container_cell = match self.env().get(var_name).map(Value::view) {
            Some(ValueView::ContainerRef(cell)) => Some(cell.clone()),
            _ => self
                .resolved_local(code, target_slot, var_name)
                .and_then(|v| match v.view() {
                    ValueView::ContainerRef(cell) => Some(cell.clone()),
                    _ => None,
                }),
        };
        if let Some(cell) = container_cell {
            // Move the contents out of the guard so the assignment can borrow
            // `&mut self` without also holding a borrow tied to `self` through
            // the cell.
            let mut inner = cell.lock().unwrap();
            let mut contents = std::mem::replace(&mut *inner, Value::NIL);
            drop(inner);
            let root_was_undef = itemize_undef_root
                && matches!(contents.view(), ValueView::Nil | ValueView::Package(..))
                && !var_name.starts_with(['@', '%']);
            let r = f(self, &mut contents);
            // What a `$` variable holds is one item, a container made for it too.
            if root_was_undef {
                contents = contents.itemize_for_element_store();
            }
            cell.store(contents);
            return r;
        }

        if self.env().contains_key(var_name) {
            let mut container = self.env().get(var_name).cloned().unwrap_or(Value::NIL);
            let root_was_undef = itemize_undef_root
                && matches!(container.view(), ValueView::Nil | ValueView::Package(..))
                && !var_name.starts_with(['@', '%']);
            f(self, &mut container)?;
            if root_was_undef {
                container = container.itemize_for_element_store();
            }
            self.env_mut().insert(var_name.to_string(), container);
        } else if let Some(mut container) = self.resolved_local(code, target_slot, var_name) {
            // The variable lives only in the locals slot (no env entry yet).
            // Without this arm the mutation would be dropped on the floor.
            f(self, &mut container)?;
            self.update_resolved_local(code, target_slot, var_name, &container);
            return Ok(());
        }

        // Also sync the updated container into the Interpreter locals slot (if any)
        // so that a later locals write-through does not restore the stale
        // pre-assignment copy from locals into env. Without this, shaped
        // array element writes like `@a[i;j] = v` can be silently lost
        // before a closure captures the env (e.g. `start { ... }`).
        if let Some(updated) = self.env().get(var_name).cloned() {
            self.update_resolved_local(code, target_slot, var_name, &updated);
        }

        // Re-register container type metadata if Arc pointer changed. Hashes
        // embed metadata in `HashData`, so the re-tagged value must be written
        // back (no-op Arc for array/instance side-table containers).
        if let Some(info) = old_type_info
            && let Some(updated) = self.env().get(var_name).cloned()
        {
            let tagged = self.tag_container_metadata(updated, info);
            self.env_mut().insert(var_name.to_string(), tagged.clone());
            self.update_resolved_local(code, target_slot, var_name, &tagged);
        }

        Ok(())
    }

    /// Multi-dimensional index assignment through a subscript CHAIN rooted at a
    /// named variable (`%o<inner>{1;2} = 5`).
    /// Stack: [value, prefix0, ..., prefixP-1, dim0, ..., dimN-1]
    // Cost: O(p + d + E), p = prefix depth, d = dimensions, E = selected slice leaves.
    pub(super) fn exec_multi_dim_index_assign_nested_op(
        &mut self,
        code: &CompiledCode,
        (name_idx, target_slot): (u32, Option<u32>),
        prefix_depth: u32,
        prefix_flags_idx: u32,
        ndims: u32,
        is_positional: bool,
    ) -> Result<(), RuntimeError> {
        let mut dims = Vec::with_capacity(ndims as usize);
        for _ in 0..ndims {
            dims.push(self.stack.pop().unwrap_or(Value::NIL));
        }
        dims.reverse();
        let dims = self.multi_dim_subscript(dims, is_positional)?;

        let prefix_depth = prefix_depth as usize;
        let mut keys = Vec::with_capacity(prefix_depth);
        for _ in 0..prefix_depth {
            keys.push(self.stack.pop().unwrap_or(Value::NIL));
        }
        keys.reverse();
        let value = self.stack.pop().unwrap_or(Value::NIL);
        let is_slice_assignment = is_multi_dim_slice(&dims, is_positional);
        let one_element = slice_of_one_element(&dims, is_positional);
        let value = self.multi_dim_rhs(value, is_slice_assignment, one_element)?;

        let flags: Vec<bool> = match code
            .constants
            .get(prefix_flags_idx as usize)
            .map(Value::view)
        {
            Some(ValueView::Array(items, ..)) => items.iter().map(|v| v.truthy()).collect(),
            _ => vec![false; prefix_depth],
        };
        let prefix: Vec<(Value, bool)> = keys
            .into_iter()
            .zip(flags.into_iter().chain(std::iter::repeat(false)))
            .collect();

        let var_name = crate::vm::vm_value_helpers::const_str(code, name_idx).to_string();
        if prefix.iter().all(|(_, positional)| *positional) && is_positional {
            let path: Vec<Value> = prefix
                .iter()
                .map(|(key, _)| key)
                .chain(&dims)
                .cloned()
                .collect();
            self.read_rows_of_dims(
                &self.subscripted_variable(code, &var_name, target_slot),
                &path,
            )?;
        }
        let assign_value = value.clone();
        let mut assigned_values = Vec::new();
        // A chain never targets a shaped array's dimensions directly, so the
        // `$`-root itemization rule always applies (as it does for the
        // un-chained op's non-shaped branch).
        let assigned_values_ref = &mut assigned_values;
        self.mutate_named_container(code, &var_name, target_slot, true, move |slf, container| {
            slf.multi_dim_assign_nested(
                container,
                &prefix,
                &dims,
                assign_value,
                is_positional,
                assigned_values_ref,
            )
        })?;

        self.stack.push(multi_dim_stored(
            is_slice_assignment,
            one_element,
            assigned_values,
            value,
        ));
        Ok(())
    }

    /// Walk the subscript-chain prefix (`<inner>` in `%o<inner>{1;2}`) down to
    /// the container the dimension group applies to, autovivifying each missing
    /// level with the bracket kind of the subscript that follows it, then hand
    /// the dimension group to `multi_dim_assign`.
    fn multi_dim_assign_nested(
        &mut self,
        target: &mut Value,
        prefix: &[(Value, bool)],
        dims: &[Value],
        value: Value,
        is_positional: bool,
        assigned_values: &mut Vec<Value>,
    ) -> Result<(), RuntimeError> {
        let Some(((key, level_positional), rest)) = prefix.split_first() else {
            return self.multi_dim_assign(target, dims, value, is_positional, assigned_values);
        };
        // A celled intermediate level — see `multi_dim_assign_slice`.
        if target.is_container_ref() {
            return self.assign_through_cell(target, |slf, inner| {
                slf.multi_dim_assign_nested(
                    inner,
                    prefix,
                    dims,
                    value,
                    is_positional,
                    assigned_values,
                )
            });
        }
        let level_positional = *level_positional;
        let key = self
            .resolve_assign_dim(target, key)?
            .into_iter()
            .next()
            .unwrap_or(Value::NIL);
        if assoc_level(target, level_positional) {
            ensure_hash(target);
            self.assign_chain_into_hash_key(
                target,
                (Value::hash_key_encode(&key), rest),
                dims,
                value,
                is_positional,
                assigned_values,
            )?;
        } else if !matches!(target.view(), ValueView::Hash(..))
            && let Some(i) = crate::vm::vm_var_multidim_helpers::index_to_usize(&key)
        {
            let old_len = target.with_array_mut(|items, _| items.len()).unwrap_or(0);
            ensure_array_size(target, i + 1);
            let r = target
                .with_array_mut(|items, _| {
                    let items = crate::value::gc_data_mut(items);
                    let r = self.assign_chain_into_slot(
                        items.elem_slot_raw(i).expect("element index in range"),
                        rest,
                        dims,
                        value,
                        is_positional,
                        assigned_values,
                    );
                    // Mark the slot written, so `ArrayData::hole_at` tells it
                    // apart from a genuine gap (ADR-0049 §1.6/§4 slice 5).
                    if r.is_ok() {
                        items.mark_initialized(i);
                    }
                    r
                })
                .transpose();
            // A refused assignment leaves no autovivified debris: rakudo throws
            // without having touched the container, so undo the growth.
            if r.is_err() && i >= old_len {
                target.with_array_mut(|items, _| {
                    crate::value::gc_data_mut(items).truncate(old_len);
                });
            }
            r?;
        } else if let ValueView::Str(s) = key.view() {
            let k = s.as_str().to_string();
            ensure_hash(target);
            self.assign_chain_into_hash_key(
                target,
                (k, rest),
                dims,
                value,
                is_positional,
                assigned_values,
            )?;
        } else {
            return Err(RuntimeError::new("Invalid index for multi-dim assignment"));
        }
        Ok(())
    }

    /// Continue a subscript chain into a Hash entry, autovivifying the key.
    /// A refused assignment removes a key this walk had to create, so a throw
    /// leaves the container exactly as rakudo does — untouched.
    fn assign_chain_into_hash_key(
        &mut self,
        target: &mut Value,
        key_and_rest: (String, &[(Value, bool)]),
        dims: &[Value],
        value: Value,
        is_positional: bool,
        assigned_values: &mut Vec<Value>,
    ) -> Result<(), RuntimeError> {
        let (key, rest) = key_and_rest;
        let r = target
            .with_hash_mut(|map| {
                let map = crate::value::gc_data_mut(map);
                let existed = map.contains_key(&key);
                let entry = map
                    .entry(key.clone())
                    .or_insert_with(|| Value::package(crate::symbol::wk::any()));
                let r = self.assign_chain_into_slot(
                    entry,
                    rest,
                    dims,
                    value,
                    is_positional,
                    assigned_values,
                );
                if r.is_err() && !existed {
                    map.remove(&key);
                }
                r
            })
            .transpose();
        r.map(|_| ())
    }

    /// Continue a subscript chain into the slot it selected. A level this
    /// assignment had to autovivify lives in a Scalar element slot, so it
    /// itemizes — the same rule `fresh_autoviv_container` applies to the
    /// single-subscript chain (`%o<a><b> = 5` renders `{:a(${:b(5)})}`).
    fn assign_chain_into_slot(
        &mut self,
        entry: &mut Value,
        rest: &[(Value, bool)],
        dims: &[Value],
        value: Value,
        is_positional: bool,
        assigned_values: &mut Vec<Value>,
    ) -> Result<(), RuntimeError> {
        let was_undef = matches!(entry.view(), ValueView::Nil | ValueView::Package(..));
        if let Some((_, next_positional)) = rest.first() {
            if was_undef {
                // The bracket kind of the NEXT subscript decides what an absent
                // level autovivifies to: `%o<a><b>` makes a Hash, `%o<a>[0]` an
                // Array.
                *entry = fresh_chain_level(*next_positional);
            }
            self.multi_dim_assign_nested(entry, rest, dims, value, is_positional, assigned_values)?;
        } else {
            // The dimension group runs against the slot as-is: it applies its
            // own autovivification rules (and, for a positional multi-dim
            // subscript, refuses to autovivify at all — see `multi_dim_assign`).
            self.multi_dim_assign(entry, dims, value, is_positional, assigned_values)?;
        }
        if was_undef {
            let v = std::mem::replace(entry, Value::NIL);
            *entry = v.itemize_for_element_store();
        }
        Ok(())
    }

    /// Multi-dimensional index assignment with generic (expression) target.
    /// Stack: [target, dim0, ..., dimN-1, value]
    // Cost: O(d + E), d = dimensions, E = selected leaves for a slice assignment.
    pub(super) fn exec_multi_dim_index_assign_generic_op(
        &mut self,
        ndims: u32,
        is_positional: bool,
    ) -> Result<(), RuntimeError> {
        let ndims = ndims as usize;
        let value = self.stack.pop().unwrap_or(Value::NIL);
        let mut dims = Vec::with_capacity(ndims);
        for _ in 0..ndims {
            dims.push(self.stack.pop().unwrap_or(Value::NIL));
        }
        dims.reverse();
        let dims = self.multi_dim_subscript(dims, is_positional)?;
        let is_slice_assignment = is_multi_dim_slice(&dims, is_positional);
        let one_element = slice_of_one_element(&dims, is_positional);
        let value = self.multi_dim_rhs(value, is_slice_assignment, one_element)?;
        let mut target = self.stack.pop().unwrap_or(Value::NIL);
        if let Some(stored) =
            self.multi_dim_store_by_own_method(&target, &dims, &value, is_positional)?
        {
            self.stack.push(stored);
            return Ok(());
        }
        if is_positional {
            self.read_rows_of_dims(&target, &dims)?;
        }
        let mut assigned_values = Vec::new();
        let is_shaped = crate::runtime::utils::is_shaped_array(&target);
        if is_shaped {
            let resolved_dims = self.resolve_multidim_indices_for_assign(&target, &dims)?;
            if is_slice_assignment {
                let values = value.as_list_items().unwrap_or_default().to_vec();
                crate::vm::vm_var_multidim_helpers::assign_shaped_slice(
                    self,
                    &mut target,
                    &resolved_dims,
                    &values,
                    &mut assigned_values,
                )?;
                self.stack
                    .push(multi_dim_stored(true, one_element, assigned_values, value));
                return Ok(());
            }
            let value = self.shaped_leaf_value(&target, value.clone(), &mut assigned_values)?;
            crate::vm::vm_var_multidim_helpers::assign_array_multidim(
                &mut target,
                &resolved_dims,
                value,
            )?;
        } else {
            self.multi_dim_assign(
                &mut target,
                &dims,
                value.clone(),
                is_positional,
                &mut assigned_values,
            )?;
        }
        self.stack.push(multi_dim_stored(
            is_slice_assignment,
            one_element,
            assigned_values,
            value,
        ));
        Ok(())
    }

    /// Resolve one assignment dimension against the current `target` container
    /// into the concrete index/key values it selects. `Whatever` expands to all
    /// existing indices/keys of `target`; an explicit list resolves any
    /// `WhateverCode` elements; a bare `WhateverCode` resolves against the
    /// length of `target`; a scalar passes through unchanged.
    pub(super) fn resolve_assign_dim(
        &mut self,
        target: &Value,
        dim: &Value,
    ) -> Result<Vec<Value>, RuntimeError> {
        let dim = normalize_multidim_dim(dim);
        let deref = target.with_deref(|v| v.descalarize().clone());
        match dim.view() {
            ValueView::Whatever => match deref.view() {
                ValueView::Array(items, ..) => {
                    Ok((0..items.len() as i64).map(Value::int).collect())
                }
                ValueView::Hash(map, ..) => Ok(map.keys().map(|k| map.typed_key(k)).collect()),
                _ => Ok(vec![]),
            },
            ValueView::Array(items, ..) => {
                let len = match deref.view() {
                    ValueView::Array(arr, ..) => Value::int(arr.len() as i64),
                    _ => Value::int(0),
                };
                let mut out = Vec::with_capacity(items.len());
                for it in items.iter() {
                    if crate::runtime::utils::holds_code(it) {
                        out.push(self.call_sub_value(it.deref_clone(), vec![len.clone()])?);
                    } else {
                        out.push(it.clone());
                    }
                }
                Ok(out)
            }
            ValueView::Sub(..) => {
                let len = match deref.view() {
                    ValueView::Array(items, ..) => Value::int(items.len() as i64),
                    _ => Value::int(0),
                };
                Ok(vec![self.call_sub_value(dim.clone(), vec![len])?])
            }
            _ => Ok(vec![dim.clone()]),
        }
    }

    /// The dimensions a multi-dim subscript names: a `||` list spread, and an
    /// itemized list as the one index or key it is (`@a[$list;0]`).
    // Cost: O(d), d = dimensions.
    pub(super) fn multi_dim_subscript(
        &mut self,
        dims: Vec<Value>,
        is_positional: bool,
    ) -> Result<Vec<Value>, RuntimeError> {
        self.read_lazy_dimensions(expand_pipe_multidim_dims(dims))?
            .into_iter()
            .map(|dim| {
                let itemized = matches!(
                    dim.view(),
                    ValueView::Array(_, kind) if kind.is_itemized()
                );
                let mut dim = self.itemized_as_single_subscript(dim, is_positional)?;
                if is_positional {
                    dim = self.complex_subscript(dim)?;
                    dim = self.object_subscript(dim)?;
                    dim = self.undefined_dimension_as_int(dim)?;
                }
                // One index, but the subscript is still a slice.
                Ok(if itemized {
                    Value::array(vec![dim])
                } else {
                    dim
                })
            })
            .collect()
    }

    /// What a multi-dim store assigns. A slice is a list assignment: its
    /// right side is the List of the values it spreads (`= 1..6` is six), read
    /// before the first store, since `@a[*;0] = @a[*;0].reverse` assigns the
    /// containers it reads from. A single element takes the whole value. Each
    /// element is a `Scalar` container (ADR-0040), so an assigned `Proxy`
    /// FETCHes on the way in and an aggregate is itemized
    /// (`@a[0;1] = %h; @a[0;1].raku` is `${...}`).
    // Cost: O(n), n = elements of the right side (bounded for an endless one).
    fn multi_dim_rhs(
        &mut self,
        value: Value,
        is_slice: bool,
        one_element: bool,
    ) -> Result<Value, RuntimeError> {
        let mut value = self.fetch_proxy_for_store(value)?;
        value.read_missing_element();
        if !is_slice {
            return Ok(Self::itemize_value_for_element_store(value));
        }
        if one_element {
            return Ok(Value::array(vec![Self::itemize_value_for_element_store(
                value,
            )]));
        }
        let mut values = self.assignment_rhs_values(&value)?;
        for value in &mut values {
            *value = Self::itemize_value_for_element_store(value.deref_container());
        }
        Ok(Value::array(values))
    }

    /// Recursively assign a value into a nested array/hash at the given
    /// dimension subscripts. Each dimension is resolved against the *actual*
    /// nested container as the descent proceeds, so nested `*`/slice/Range/Seq
    /// dimensions select the correct indices at every level (a flat pre-pass
    /// cannot — a deeper `*` needs the inner container's length, not the
    /// outermost). A scalar-only subscript assigns the whole RHS to the single
    /// leaf; a subscript containing any slice dimension flattens the RHS list
    /// and assigns element-wise across the leaf cross-product in row-major
    /// order (extra leaves get `Any`, raku list-assignment semantics).
    fn multi_dim_assign(
        &mut self,
        target: &mut Value,
        dims: &[Value],
        value: Value,
        is_positional: bool,
        assigned_values: &mut Vec<Value>,
    ) -> Result<(), RuntimeError> {
        // A POSITIONAL multi-dim subscript does not autovivify its invocant:
        // `ASSIGN-POS` has no candidate taking more than one index on an
        // undefined invocant, so `my $x; $x[0;1] = 5` and `%o<i>[0;1] = 5`
        // (with `%o<i>` absent) throw `X::Multi::NoMatch`. The associative
        // spelling does autovivify — `ASSIGN-KEY` is defined on `Any:U`, which
        // is why `my $x; $x{1;2} = 5` builds the nested Hash chain.
        // A slice stores each element by its own path, which does.
        if is_positional
            && dims.len() >= 2
            && !is_multi_dim_slice(dims, is_positional)
            && matches!(target.view(), ValueView::Nil | ValueView::Package(..))
        {
            return Err(assign_pos_no_match(target, dims, &value));
        }
        // Under 6.d an ASSOCIATIVE multi-dim subscript is a slice lvalue --
        // raku hands back a `List` even for all-scalar keys, so the assignment
        // is a list assignment: `%h{1;2} = [1,2,3]` stores `1` at the single
        // leaf, where the positional `@a[0;1] = [1,2,3]` (and 6.e's
        // single-element associative subscript) stores the whole array.
        if is_multi_dim_slice(dims, is_positional) {
            let values = value.as_list_items().unwrap_or_default().to_vec();
            let mut vi = 0usize;
            self.multi_dim_assign_slice(
                target,
                dims,
                &values,
                &mut vi,
                is_positional,
                assigned_values,
            )
        } else {
            self.multi_dim_assign_scalar(target, dims, value, is_positional, assigned_values)
        }
    }

    /// Slice-distribution arm of `multi_dim_assign`: walk the leaf
    /// cross-product in row-major order, pulling the next RHS element for each
    /// leaf.
    fn multi_dim_assign_slice(
        &mut self,
        target: &mut Value,
        dims: &[Value],
        values: &[Value],
        vi: &mut usize,
        is_positional: bool,
        assigned_values: &mut Vec<Value>,
    ) -> Result<(), RuntimeError> {
        if dims.is_empty() {
            // The level above pushed what this element holds.
            let v = assigned_values.last().cloned().unwrap_or(Value::NIL);
            // Write through a `ContainerRef` leaf (Track B element cell /
            // `:=`-bound element) so every snapshot holder observes the write.
            Value::assign_element_slot(target, v);
            return Ok(());
        }
        // A celled intermediate level: mutate the cell's inner value under its
        // lock (shared by every snapshot) instead of failing `with_array_mut`.
        if target.is_container_ref() {
            return self.assign_through_cell(target, |slf, inner| {
                slf.multi_dim_assign_slice(inner, dims, values, vi, is_positional, assigned_values)
            });
        }
        let keys = self.resolve_assign_dim(target, &dims[0])?;
        let rest = &dims[1..];
        let assoc = assoc_level(target, is_positional);
        for key in keys {
            if rest.is_empty() {
                // The next value of the right side, or the element's default
                // past its end.
                let v = values.get(*vi).cloned().unwrap_or(Value::NIL);
                *vi += 1;
                let v = self.leaf_store_value(target, StoredLeaf::At(&key), v)?;
                assigned_values.push(v);
            }
            if rest.is_empty()
                && let Some(v) = assigned_values.last()
                && self.store_through_bound_proxy(target, &key, is_positional, v)?
            {
                continue;
            }
            if assign_through_scalar(target, &key, is_positional)? {
                self.multi_dim_assign_slice(
                    target,
                    rest,
                    values,
                    vi,
                    is_positional,
                    assigned_values,
                )?;
                continue;
            }
            if assoc {
                refuse_immutable_map(target, &key, rest.is_empty())?;
                ensure_hash(target);
                target
                    .with_hash_mut(|map| {
                        let map = crate::value::gc_data_mut(map);
                        let entry = assoc_entry(map, &key, rest.is_empty());
                        let r = self.multi_dim_assign_slice(
                            entry,
                            rest,
                            values,
                            vi,
                            is_positional,
                            assigned_values,
                        );
                        itemize_assoc_leaf(entry, rest.is_empty());
                        r
                    })
                    .transpose()?;
            } else if !matches!(target.view(), ValueView::Hash(..))
                && let Some(i) = crate::vm::vm_var_multidim_helpers::index_to_usize(&key)
            {
                refuse_immutable_row(target, i, rest.is_empty(), true)?;
                ensure_array_size(target, i + 1);
                let rest_is_leaf = rest.is_empty();
                target
                    .with_array_mut(|items, kind| {
                        let items = crate::value::gc_data_mut(items);
                        let r = self.multi_dim_assign_slice(
                            items.elem_slot_raw(i).expect("element index in range"),
                            rest,
                            values,
                            vi,
                            is_positional,
                            assigned_values,
                        );
                        // See the matching comment in `multi_dim_assign_scalar`
                        // (ADR-0049 §1.6/§4 slice 5).
                        if rest_is_leaf {
                            items.mark_initialized(i);
                        } else {
                            self.reset_nil_element(items, *kind, i, assigned_values);
                        }
                        r
                    })
                    .transpose()?;
            } else if let ValueView::Str(s) = key.view() {
                ensure_hash(target);
                target
                    .with_hash_mut(|map| {
                        let map = crate::value::gc_data_mut(map);
                        let entry = map
                            .entry(s.as_str().to_string())
                            .or_insert_with(|| Value::package(crate::symbol::wk::any()));
                        self.multi_dim_assign_slice(
                            entry,
                            rest,
                            values,
                            vi,
                            is_positional,
                            assigned_values,
                        )
                    })
                    .transpose()?;
            }
        }
        Ok(())
    }

    /// Scalar (single-leaf) arm of `multi_dim_assign`: navigate one index/key
    /// per dimension and assign the whole RHS at the leaf.
    fn multi_dim_assign_scalar(
        &mut self,
        target: &mut Value,
        dims: &[Value],
        value: Value,
        is_positional: bool,
        stored: &mut Vec<Value>,
    ) -> Result<(), RuntimeError> {
        if dims.is_empty() {
            // Write through a `ContainerRef` leaf — see `multi_dim_assign_slice`.
            Value::assign_element_slot(target, value);
            return Ok(());
        }
        // A celled intermediate level — see `multi_dim_assign_slice`.
        if target.is_container_ref() {
            return self.assign_through_cell(target, |slf, inner| {
                slf.multi_dim_assign_scalar(inner, dims, value, is_positional, stored)
            });
        }
        // An object that serves the subscript with its own `AT-POS`/`AT-KEY`:
        // the step goes through it, into the container it answers.
        if let Some(read) = self.sole_store_accessor(target, is_positional) {
            if dims.len() == 1 {
                if let Some(stored) =
                    self.assign_through_object_location(target, &dims[0], &value, is_positional)
                {
                    return stored;
                }
            } else {
                let mut step = self.try_compiled_method_or_interpret(
                    target.clone(),
                    read,
                    vec![dims[0].clone()],
                )?;
                return self.multi_dim_assign_scalar(
                    &mut step,
                    &dims[1..],
                    value,
                    is_positional,
                    stored,
                );
            }
        }
        let key = self
            .resolve_assign_dim(target, &dims[0])?
            .into_iter()
            .next()
            .unwrap_or(Value::NIL);
        let rest = &dims[1..];
        if rest.is_empty() && self.store_through_bound_proxy(target, &key, is_positional, &value)? {
            return Ok(());
        }
        if assign_through_scalar(target, &key, is_positional)? {
            return self.multi_dim_assign_scalar(target, rest, value, is_positional, stored);
        }
        // An array index that arrives as a non-Int scalar (`"0"`, `0e0`, `0/1`)
        // is coerced to its integer when the target is (or autovivifies to) an
        // array; only a genuine hash target keeps the string as a key.
        if assoc_level(target, is_positional) {
            refuse_immutable_map(target, &key, rest.is_empty())?;
            ensure_hash(target);
            let value = self.leaf_or_deeper(target, &key, rest, value, stored)?;
            target
                .with_hash_mut(|map| {
                    let map = crate::value::gc_data_mut(map);
                    let entry = assoc_entry(map, &key, rest.is_empty());
                    let r = self.multi_dim_assign_scalar(entry, rest, value, is_positional, stored);
                    itemize_assoc_leaf(entry, rest.is_empty());
                    r
                })
                .transpose()?;
        } else if !matches!(target.view(), ValueView::Hash(..))
            && let Some(i) = crate::vm::vm_var_multidim_helpers::index_to_usize(&key)
        {
            refuse_immutable_row(target, i, rest.is_empty(), false)?;
            ensure_array_size(target, i + 1);
            let rest_is_leaf = rest.is_empty();
            let value = self.leaf_or_deeper(target, &key, rest, value, stored)?;
            target
                .with_array_mut(|items, kind| {
                    let items = crate::value::gc_data_mut(items);
                    let r = self.multi_dim_assign_scalar(
                        items.elem_slot_raw(i).expect("element index in range"),
                        rest,
                        value,
                        is_positional,
                        stored,
                    );
                    // Record the write in the embedded `initialized` set
                    // (ADR-0049 §1.6/§4 slice 5) exactly when this array is
                    // the *immediate* parent of the just-written leaf, so
                    // `ArrayData::hole_at` tells an explicitly-assigned
                    // `Any`/type-object value apart from a genuine gap --
                    // this multidim autoviv path otherwise never marks it.
                    if rest_is_leaf {
                        items.mark_initialized(i);
                    } else {
                        self.reset_nil_element(items, *kind, i, stored);
                    }
                    r
                })
                .transpose()?;
        } else if let ValueView::Str(s) = key.view() {
            ensure_hash(target);
            let value = self.leaf_or_deeper(target, &key, rest, value, stored)?;
            target
                .with_hash_mut(|map| {
                    let map = crate::value::gc_data_mut(map);
                    let entry = map
                        .entry(s.as_str().to_string())
                        .or_insert_with(|| Value::package(crate::symbol::wk::any()));
                    self.multi_dim_assign_scalar(entry, rest, value, is_positional, stored)
                })
                .transpose()?;
        } else {
            return Err(RuntimeError::new("Invalid index for multi-dim assignment"));
        }
        Ok(())
    }

    /// What one element of the shaped array `target` holds after a store of
    /// `value`; `stored` gets it as in [`Self::leaf_or_deeper`].
    // Cost: O(1).
    fn shaped_leaf_value(
        &mut self,
        target: &Value,
        value: Value,
        stored: &mut Vec<Value>,
    ) -> Result<Value, RuntimeError> {
        if !crate::value::native_store_refuses(&value) {
            return Ok(value);
        }
        let value = self.leaf_store_value(target, StoredLeaf::Shaped, value)?;
        stored.push(value.clone());
        Ok(value)
    }

    /// `value` as the step at `key` of `row` passes it on: what the element
    /// holds after the store when `rest` is empty, else unchanged for the
    /// level below. `stored` gets it when the element holds something else
    /// than `value` (a `Nil` that reset it).
    // Cost: O(1) expected.
    fn leaf_or_deeper(
        &mut self,
        row: &Value,
        key: &Value,
        rest: &[Value],
        value: Value,
        stored: &mut Vec<Value>,
    ) -> Result<Value, RuntimeError> {
        if !rest.is_empty() || !crate::value::native_store_refuses(&value) {
            return Ok(value);
        }
        let value = self.leaf_store_value(row, StoredLeaf::At(key), value)?;
        stored.push(value.clone());
        Ok(value)
    }

    /// `@a[0;0] = Nil` over an `@a[0]` that is no array stores in `@a[0]`
    /// itself, an element: it resets, as `@a[0] = Nil` does.
    // Cost: O(1).
    fn reset_nil_element(
        &mut self,
        items: &mut crate::value::ArrayData,
        kind: crate::value::ArrayKind,
        i: usize,
        stored: &mut [Value],
    ) {
        if !items.get(i).is_some_and(Value::is_nil) {
            return;
        }
        let default = items.nil_store_default(kind, |t| self.nominal_element_type_object(t));
        if let Some(last) = stored.last_mut() {
            *last = default.clone();
        }
        if let Some(slot) = items.elem_slot_raw(i) {
            *slot = default;
        }
    }

    /// Run `f` against a snapshot of a `ContainerRef` target's inner value and
    /// store the result back through the cell — the write-through arm the
    /// multidim assign recursions use for celled intermediate levels.
    ///
    /// The lock is NOT held across `f`: a dimension may be a block/WhateverCode
    /// whose user code can read the same cell (any read derefs it under its
    /// mutex), and the cell mutex is not re-entrant. Plain `=` carries no
    /// cross-thread atomicity contract anyway (`cas` is the atomic op, and it
    /// does hold the cell lock for its whole compare+set); what the cell
    /// buys plain assignment is *visibility* — every snapshot holder shares it.
    fn assign_through_cell(
        &mut self,
        target: &Value,
        f: impl FnOnce(&mut Self, &mut Value) -> Result<(), RuntimeError>,
    ) -> Result<(), RuntimeError> {
        let ValueView::ContainerRef(c) = target.view() else {
            unreachable!("assign_through_cell caller checked is_container_ref");
        };
        let cell = c.clone();
        let mut inner = cell.load();
        let r = f(self, &mut inner);
        *cell.lock().unwrap_or_else(|e| e.into_inner()) = inner;
        r
    }

    /// Resolve WhateverCode indices for multidim assignment.
    fn resolve_multidim_indices_for_assign(
        &mut self,
        target: &Value,
        indices: &[Value],
    ) -> Result<Vec<Value>, RuntimeError> {
        let mut resolved = Vec::with_capacity(indices.len());
        // A file-scoped `@a` shared across frames arrives as a `ContainerRef`
        // cell; read through it so the WhateverCode length probe (and the
        // navigation below) sees the real array.
        let mut current = target.with_deref(|v| v.descalarize().clone());
        for idx in indices {
            if matches!(idx.view(), ValueView::Whatever) {
                // * means "all existing indices" - expand to 0..len
                let len = match current.view() {
                    ValueView::Array(items, ..) => items.len(),
                    ValueView::Hash(..) => {
                        // For hashes, * means all existing keys
                        if let ValueView::Hash(map, ..) = current.view() {
                            let keys: Vec<Value> = map.keys().map(|k| map.typed_key(k)).collect();
                            let result = Value::real_array(keys);
                            resolved.push(result);
                            continue;
                        }
                        0
                    }
                    _ => 0,
                };
                let all_indices: Vec<Value> = (0..len as i64).map(Value::int).collect();
                let result = Value::real_array(all_indices);
                // Don't advance current - Whatever applies to all elements
                resolved.push(result);
            } else if let ValueView::Sub(..) = idx.view() {
                let len = match current.view() {
                    ValueView::Array(items, ..) => Value::int(items.len() as i64),
                    _ => Value::int(0),
                };
                let result = self.call_sub_value(idx.clone(), vec![len])?;
                current = crate::vm::vm_var_multidim_helpers::index_array_multidim(
                    &current,
                    std::slice::from_ref(&result),
                    false,
                )
                .unwrap_or(Value::NIL);
                resolved.push(result);
            } else if let ValueView::Array(items, ..) = idx.view() {
                // Resolve any Sub/WhateverCode elements within the array
                let len = match current.view() {
                    ValueView::Array(arr, ..) => Value::int(arr.len() as i64),
                    _ => Value::int(0),
                };
                let mut resolved_items = Vec::with_capacity(items.len());
                for item in items.iter() {
                    if crate::runtime::utils::holds_code(item) {
                        let result =
                            self.vm_call_sub_value(item.deref_clone(), vec![len.clone()])?;
                        resolved_items.push(result);
                    } else {
                        resolved_items.push(item.clone());
                    }
                }
                let result = Value::real_array(resolved_items);
                resolved.push(result);
            } else {
                current = crate::vm::vm_var_multidim_helpers::index_array_multidim(
                    &current,
                    std::slice::from_ref(idx),
                    false,
                )
                .unwrap_or(Value::NIL);
                resolved.push(idx.clone());
            }
        }
        Ok(resolved)
    }
}

/// Whether a multi-dimensional subscript of `target` may name slots to bind.
/// Any other value (a Seq, a Match) is read as the rvalue subscript reads it.
// Cost: O(1).
fn may_hold_slots(target: &Value) -> bool {
    target.with_deref(|held| match held.view() {
        ValueView::Scalar(inner) => may_hold_slots(inner),
        ValueView::Array(..)
        | ValueView::Hash(..)
        | ValueView::Mixin(..)
        | ValueView::Package(..)
        | ValueView::Nil => true,
        _ => false,
    })
}

/// Whether an associative multi-dim subscript carries 6.d multislice
/// semantics: the subscript is an lvalue/rvalue `List`, one element per
/// selected leaf, even when every dimension is a single key. 6.e replaced
/// that with plain single-element semantics (`roast/S32-hash/
/// multislice-6e.t` pins the 6.e side).
pub(super) fn assoc_multislice(is_positional: bool) -> bool {
    !is_positional && !crate::parser::current_language_version().starts_with("6.e")
}

/// Whether a multi-dim read against this target walks an Associative --
/// the level a `{...}` subscript indexes by key.
///
/// An UNDEFINED target counts: multislice-ness is a property of the
/// SUBSCRIPT FORM, not of what the container happens to hold yet, and rakudo
/// hands back the wrapper for every not-yet-existing intermediate --
/// `my %o; (%o<i>{1;2}).raku` is `(Any,)`, as are the `my $x; $x{1;2}` and
/// `my @a; @a[0]{1;2}` spellings. Without this the chain-rooted
/// `%o<i>{1;2} //= 7` saw a bare `Nil`, found it undefined and stored --
/// where the named-rooted `%h{1;2} //= 7` correctly did nothing, so the two
/// spellings of one construct disagreed.
///
/// A DEFINED non-associative target (`my %o = i => 5; %o<i>{1;2}`) is a
/// different case: rakudo throws "Type Int does not support associative
/// indexing" where mutsu still answers `Nil`. That gap is untouched here.
fn walks_associative(target: &Value) -> bool {
    matches!(
        target.with_deref(|v| v.descalarize().clone()).view(),
        ValueView::Hash(..)
            | ValueView::Pair(..)
            | ValueView::ValuePair(..)
            // Undefined: `Nil`, or a type object (`Any`, the value a
            // not-yet-autovivified intermediate reads as).
            | ValueView::Nil
            | ValueView::Package(_)
    )
}

/// Whether a slice lvalue names one element for the program: 6.e takes a
/// `*-1` dimension as the index it computes.
// Cost: O(d), d = dimensions.
fn slice_of_one_element(dims: &[Value], is_positional: bool) -> bool {
    !assoc_multislice(is_positional) && !dims.iter().any(dim_is_read_slice)
}

/// What a multi-dim store answers: the List of the elements a slice assigned,
/// or the one value (`one_element` is [`slice_of_one_element`]), which is in
/// `assigned` when the element holds something else than the right side.
// Cost: O(1).
fn multi_dim_stored(
    is_slice: bool,
    one_element: bool,
    assigned: Vec<Value>,
    value: Value,
) -> Value {
    if !is_slice {
        assigned.into_iter().next().unwrap_or(value)
    } else if one_element {
        assigned.into_iter().next().unwrap_or(Value::NIL)
    } else {
        Value::array(assigned)
    }
}

/// Whether a multi-dim subscript with these dimensions is a slice lvalue, whose
/// assignment is a list assignment.
// Cost: O(d), d = dimensions.
pub(super) fn is_multi_dim_slice(dims: &[Value], is_positional: bool) -> bool {
    (assoc_multislice(is_positional) && dims.len() >= 2) || dims.iter().any(dim_is_multi)
}

/// True when `idx` selects nothing real in the array `cur`: past the end, or
/// an unfilled hole (`Nil` / a type object) that a descent would have to
/// vivify.
fn array_index_is_hole(cur: &Value, idx: usize) -> bool {
    let ValueView::Array(arc, _) = cur.view() else {
        return false;
    };
    match arc.get(idx) {
        None => true,
        Some(v) => is_missing_level(v),
    }
}

/// Whether the stored element `v` holds nothing a further subscript can enter.
// Cost: O(1).
fn is_missing_level(v: &Value) -> bool {
    match v.view() {
        ValueView::ContainerRef(cell) => {
            crate::value::is_container_hole(&cell.lock().unwrap_or_else(|e| e.into_inner()))
        }
        other => matches!(other, ValueView::Nil | ValueView::Package(..)),
    }
}

/// Build the deferred vivification token for a bind whose descent ran into a
/// hole at `first`: rooted on `cur`'s storage, with one step of the same kind
/// per remaining dimension. Returns `None` when a remaining dimension is not a
/// plain index (the caller then falls back to a plain read).
fn deferred_multi_dim_token(
    cur: &Value,
    first: crate::value::EntryStep,
    rest: &[Value],
) -> Option<Value> {
    use crate::value::{EntryRoot, EntryStep};
    let (root, by_key) = match cur.view() {
        ValueView::Array(arc, _) => (EntryRoot::Array(arc.clone()), false),
        ValueView::Hash(map) => (EntryRoot::Hash(map.clone()), true),
        _ => return None,
    };
    let mut path = vec![first];
    for dim in rest {
        path.push(if by_key {
            EntryStep::Key(Value::hash_key_encode(dim))
        } else {
            EntryStep::Index(crate::vm::vm_var_multidim_helpers::index_to_usize(dim)?)
        });
    }
    Some(Value::hash_entry_ref(root, path))
}

/// The leaves a slice selects below the missing level `first` of `cur`: one deferred
/// token per combination of the remaining indices. `*` reads the missing row as
/// a one-element list, which leaves nothing to write to.
/// Returns `None` when a remaining dimension needs the row's length.
// Cost: O(E * d), E = selected leaves, d = remaining dimensions.
fn deferred_multi_dim_leaves(
    cur: &Value,
    first: crate::value::EntryStep,
    rest: &[Value],
    out: &mut Vec<Value>,
) -> Option<()> {
    let mut paths: Vec<Vec<Value>> = vec![Vec::with_capacity(rest.len())];
    for dim in rest {
        let dim = normalize_multidim_dim(dim);
        let choices = match dim.view() {
            ValueView::Whatever => return None,
            ValueView::Array(items, ..) => items.to_vec(),
            _ => vec![dim.clone()],
        };
        paths = paths
            .iter()
            .flat_map(|path| {
                choices.iter().map(move |choice| {
                    let mut path = path.clone();
                    path.push(choice.clone());
                    path
                })
            })
            .collect();
    }
    for path in &paths {
        out.push(deferred_multi_dim_token(cur, first.clone(), path)?.into_container_ref());
    }
    Some(())
}

/// What the dimensions `rest` read below a level that does not exist: `Any` for
/// plain indices, and for a slice one `Any` per selected leaf. `*` selects one
/// element of a missing row (`Any` as a one-element list) and no key of a
/// missing hash.
// Cost: O(E + d), E = selected leaves, d = dimensions.
fn missing_multi_dim_read(rest: &[Value], is_positional: bool) -> Value {
    let any = || Value::package(crate::symbol::wk::any());
    let mut leaves: Option<usize> = None;
    for dim in rest {
        let selected = match normalize_multidim_dim(dim).view() {
            ValueView::Whatever => usize::from(is_positional),
            ValueView::Array(items, ..) => items.len(),
            _ => continue,
        };
        leaves = Some(leaves.unwrap_or(1) * selected);
    }
    match leaves {
        Some(count) => Value::array((0..count).map(|_| any()).collect()),
        None => any(),
    }
}

/// Whether a multi-dimensional subscript asks the `AT-POS` of `target`, a
/// value with a role mixed in. An allomorph is a mixin only in how it is
/// stored: it is read as the scalar it is.
// Cost: O(1).
pub(super) fn reads_through_at_pos(target: &Value) -> bool {
    matches!(target.view(), ValueView::Mixin(..))
        && !crate::value::types::is_plain_allomorph(target)
}

/// What the dimensions `rest` read below a hash's value that does not do
/// `Associative`: the Failure of its `AT-KEY`, one per selected leaf. `None`
/// for a value to walk into.
// Cost: O(E + d), E = selected leaves, d = dimensions.
pub(super) fn not_associative(value: &Value, rest: &[Value]) -> Option<Value> {
    if rest.is_empty() {
        return None;
    }
    let plain = value.deref_container().into_descalarized();
    if matches!(plain.view(), ValueView::Nil | ValueView::Package(..)) {
        return Some(missing_multi_dim_read(rest, false));
    }
    if !(crate::vm::vm_multidim_level_read::is_core_scalar(&plain)
        || plain.is_range()
        || matches!(plain.view(), ValueView::Array(..)))
    {
        return None;
    }
    Some(not_associative_leaves(&plain, rest))
}

/// The Failure of `value`'s `AT-KEY`, one per leaf that `rest` selects.
// Cost: O(E + d), E = selected leaves, d = dimensions.
fn not_associative_leaves(value: &Value, rest: &[Value]) -> Value {
    let failure = || crate::runtime::any_at_key_value(value);
    match missing_multi_dim_read(rest, true).as_list_items() {
        Some(leaves) => Value::array(leaves.iter().map(|_| failure()).collect()),
        None => failure(),
    }
}

/// The dimensions `dims` read below a defined scalar, which is a list of one:
/// index 0 is the value, any other is out of range. `None` for a target or a
/// dimension the general walk reads.
// Cost: O(n * d), n = indices of the first dimension, d = dimensions.
fn scalar_level_read(target: &Value, dims: &[Value]) -> Option<Value> {
    let plain = target.deref_container().into_descalarized();
    if !(crate::vm::vm_multidim_level_read::is_core_scalar(&plain)
        || matches!(
            plain.view(),
            ValueView::Hash(..) | ValueView::Pair(..) | ValueView::ValuePair(..)
        ))
    {
        return None;
    }
    let index = |dim: &Value| match dim.view() {
        ValueView::Int(i) => Some(i),
        _ => None,
    };
    let out_of_range = |i: i64| RuntimeError::out_of_range_failure("Index", Value::int(i), "0..0");
    match (normalize_multidim_dim(&dims[0]).view(), &dims[1..]) {
        (ValueView::Int(i), _) if i > 0 => Some(out_of_range(i)),
        (ValueView::Array(items, ..), []) if items.iter().any(|d| index(d) != Some(0)) => items
            .iter()
            .map(|d| match index(d)? {
                0 => Some(target.clone()),
                i if i > 0 => Some(out_of_range(i)),
                _ => None,
            })
            .collect::<Option<Vec<_>>>()
            .map(Value::array),
        _ => None,
    }
}

/// `dims` for a hash of `entries` entries read by position: a `*` counts the
/// entries, but only index 0 is there. No dimensions are left where a `*`
/// counts none.
// Cost: O(d), d = dimensions.
fn hash_as_one_item(entries: usize, dims: &[Value]) -> Result<Vec<Value>, RuntimeError> {
    let is_star = |dim: &Value| matches!(dim.view(), ValueView::Whatever);
    if !dims.iter().any(is_star) {
        return Ok(dims.to_vec());
    }
    match entries {
        0 => Ok(Vec::new()),
        1 => Ok(dims
            .iter()
            .map(|dim| match is_star(dim) {
                true => Value::array(vec![Value::int(0)]),
                false => dim.clone(),
            })
            .collect()),
        _ => Err(RuntimeError::out_of_range("Index", Value::int(1), "0..0")),
    }
}

/// What `@a[7;1]` of a `my Array[Int] @a`, and `%h{"a";"b"}` of a
/// `my Hash[Int] %h`, read where no row is: the element type of the rows.
/// `None` when a level of the `levels` ones has no such type.
// Cost: O(d), d = levels, plus the length of the type's name.
fn missing_typed_element(target: &Value, levels: usize) -> Option<Value> {
    let plain = target.deref_container();
    let (of, row) = match plain.descalarize().view() {
        ValueView::Array(items, _) => (items.value_type.clone()?, "Array["),
        ValueView::Hash(map) => (map.value_type.clone()?, "Hash["),
        _ => return None,
    };
    let mut of = of.as_str();
    for _ in 1..levels {
        of = of.strip_prefix(row)?.strip_suffix(']')?;
    }
    (!of.contains(',')).then(|| Value::package(crate::symbol::Symbol::intern(of)))
}

/// `result`, or its leaves where it `is_slice`, with `of` for what is not there:
/// no element of a typed container is the type object `Any`.
// Cost: O(1) for a leaf, O(n) for a slice of n leaves.
fn fill_missing_leaves(result: Value, is_slice: bool, of: &Value) -> Value {
    let missing = |leaf: &Value| {
        leaf.is_nil()
            || matches!(leaf.view(), ValueView::Package(name) if name == crate::sym!("Any"))
    };
    if missing(&result) {
        return of.clone();
    }
    let filled: Option<Vec<Value>> = match result.view() {
        ValueView::Array(items, kind)
            if is_slice && !kind.is_itemized() && items.iter().any(missing) =>
        {
            Some(
                items
                    .iter()
                    .map(|leaf| {
                        if missing(leaf) {
                            of.clone()
                        } else {
                            leaf.clone()
                        }
                    })
                    .collect(),
            )
        }
        _ => None,
    };
    filled.map_or(result, Value::array)
}

/// Read from a hash using one multi-dim dimension, recursing for the rest.
/// The dimension may be a single key (scalar), a list of keys (slice), or
/// `*` (all values). A missing key reads as `Nil`.
/// A Match under an ASSOCIATIVE multi-dim subscript (`$m{*;'c'}`) is its
/// named-capture hash; every other value is unchanged.
// Cost: O(c), c = named captures (the map is cloned).
fn assoc_walk_level(value: Value) -> Value {
    if value.match_list().is_some()
        && let Some(named) = value.match_named()
    {
        return named;
    }
    value
}

/// Normalize a multi-dim subscript dimension into the shapes the indexing
/// logic understands. A `Range`/`Seq` dimension is a multi-index slice, so
/// it is expanded into an explicit `Array` of indices (matching how a bare
/// `(0,1,2)` list dimension is already handled). Scalars, `Whatever`,
/// `WhateverCode` (`Sub`), and `Array` dimensions are returned unchanged.
/// Expand a `||`-spread subscript's single dimension into the real
/// dimensions. `@a[|| @list]` parses to a one-dimension `MultiDimIndex`
/// whose sole dimension is the `||` operand list; each ELEMENT of that list
/// is a subscript dimension (`@a[|| ((0,1),0)]` ≡ `@a[(0,1);0]`). A single-
/// dimension `MultiDimIndex` is produced ONLY by `||` (a `;`-list has 2+
/// dims and a lone index parses to `Index`), so this expansion is
/// unambiguous. A scalar operand (`@a[|| 5]` ≡ `@a[5]`) stays one dimension.
pub(super) fn expand_pipe_multidim_dims(dims: Vec<Value>) -> Vec<Value> {
    if dims.len() == 1
        && let Some(items) = dims[0].as_list_items()
    {
        return items.to_vec();
    }
    dims
}

pub(crate) fn normalize_multidim_dim(dim: &Value) -> Value {
    // An unbounded-end range (`1..*` lowered to an Inf / i64::MAX end)
    // cannot be expanded eagerly (capacity overflow); the indexing sites
    // expand it per level via `expand_unbounded_range_dim`. Classify it as
    // an (empty) slice dimension here without materializing anything.
    if crate::runtime::utils::subscript_range_end_unbounded(dim) {
        return Value::array(Vec::new());
    }
    match dim.view() {
        ValueView::Range(..)
        | ValueView::RangeExcl(..)
        | ValueView::RangeExclStart(..)
        | ValueView::RangeExclBoth(..)
        | ValueView::GenericRange { .. } => Value::array(expand_range_to_list(dim, usize::MAX)),
        ValueView::Seq(items) | ValueView::HyperSeq(items) | ValueView::RaceSeq(items) => {
            Value::array(items.to_vec())
        }
        _ => dim.clone(),
    }
}

/// A freshly autovivified *intermediate* chain level, per the bracket kind
/// of the subscript that will index it. Not itemized here — the caller
/// itemizes once, after the descent.
fn fresh_chain_level(positional: bool) -> Value {
    if positional {
        Value::real_array(Vec::new())
    } else {
        Value::hash(ValueMap::default())
    }
}

/// Whether a multi-dim subscript dimension puts the assignment into slice
/// (list-distributing) context rather than single-element context. After
/// normalization, `Whatever`, an explicit index list, and a `WhateverCode`
/// (`Sub`, e.g. `*-1`) all make a multi-dim subscript a slice: raku assigns
/// the RHS list element-wise to the selected leaves, so a single leaf takes
/// only the first RHS element (`@a[0;0;*-1] = (7,8,9)` stores `7`). A plain
/// scalar index keeps single-element semantics (`@a[0;0;0] = (7,8,9)`
/// stores the whole list).
fn dim_is_multi(dim: &Value) -> bool {
    matches!(
        normalize_multidim_dim(dim).view(),
        ValueView::Whatever | ValueView::Array(..) | ValueView::Sub(..)
    )
}

/// The container of element `index` of the array `level`. An element of a List
/// is what the List holds: a container of its own, or a bare value.
// Cost: O(1) amortized.
fn leaf_slot(level: &Value, index: usize) -> Option<Value> {
    let ValueView::Array(items, kind) = level.view() else {
        return None;
    };
    if kind.is_real_array() {
        return level.array_slot_ref(index, true);
    }
    Some(
        items
            .get(index)
            .cloned()
            .unwrap_or_else(|| Value::package(crate::symbol::wk::any())),
    )
}

/// Whether a multi-dim subscript dimension makes a READ into a slice (a
/// one-or-more-element List) rather than a bare scalar. Agrees with
/// `dim_is_multi` for `Whatever`/an explicit index list, but a
/// `WhateverCode`/block `Sub` dimension slices only under 6.d and
/// earlier: `roast/S32-array/multislice-6e.t` measures `@array[*-1;0;0]`
/// as the bare `42` under `use v6.e.PREVIEW`, where 6.d (rakudo's
/// current default) gives `(42,)` -- the same 6.e exception
/// `assoc_multislice` already carves out for an associative subscript.
pub(super) fn dim_is_read_slice(dim: &Value) -> bool {
    match normalize_multidim_dim(dim).view() {
        ValueView::Whatever | ValueView::Array(..) => true,
        ValueView::Sub(..) => !crate::parser::current_language_version().starts_with("6.e"),
        _ => false,
    }
}

/// The `X::Multi::NoMatch` rakudo throws when a positional multi-dim
/// subscript is assigned through an undefined invocant. The reported
/// capture is `ASSIGN-POS(<invocant>:U: <dim>, ..., <assignee>)`.
fn assign_pos_no_match(target: &Value, dims: &[Value], value: &Value) -> RuntimeError {
    fn smiley(v: &Value) -> &'static str {
        if matches!(v.view(), ValueView::Nil | ValueView::Package(..)) {
            ":U"
        } else {
            ":D"
        }
    }
    let invocant = match target.view() {
        ValueView::Package(sym) => sym.resolve(),
        _ => "Any".to_string(),
    };
    let args = dims
        .iter()
        .chain(std::iter::once(value))
        .map(|v| format!("{}{}", crate::runtime::utils::value_type_name(v), smiley(v)))
        .collect::<Vec<_>>()
        .join(", ");
    let name = format!("ASSIGN-POS({invocant}:U: {args})");
    let msg = format!("Cannot resolve caller {name}; none of these signatures matches:");
    let mut attrs = std::collections::HashMap::new();
    attrs.insert("name".to_string(), Value::str(name));
    attrs.insert("message".to_string(), Value::str(msg.clone()));
    let ex = Value::make_instance(crate::sym!("X::Multi::NoMatch"), attrs);
    let mut err = RuntimeError::new(msg);
    err.exception = Some(Box::new(ex));
    err
}

/// Refuse a store into element `i` of `row` when `row` is a List (its plain
/// values are no containers, and it does not grow) or an immutable positional
/// value that is no array at all (a `Range`, a `Seq`). A slice store names the
/// value it cannot write, as rakudo's does.
// Cost: O(1); O(e) for the message of a refusal, e = elements.
fn refuse_immutable_row(
    row: &Value,
    i: usize,
    is_leaf: bool,
    is_slice: bool,
) -> Result<(), RuntimeError> {
    let refused = match row.descalarize().view() {
        ValueView::Array(items, kind) if kind.is_immutable_list() => match items.get(i) {
            Some(slot)
                if !is_leaf && !crate::vm::vm_multidim_level_read::is_core_scalar(slot)
                    || matches!(
                        slot.view(),
                        ValueView::ContainerRef(_) | ValueView::Scalar(_)
                    ) =>
            {
                return Ok(());
            }
            Some(slot) if is_slice => slot.clone(),
            _ => {
                return Err(
                    crate::vm::vm_var_assign_index_named::immutable_list_refusal(&items, kind, i),
                );
            }
        },
        ValueView::Range(..)
        | ValueView::RangeExcl(..)
        | ValueView::RangeExclStart(..)
        | ValueView::RangeExclBoth(..)
        | ValueView::GenericRange { .. }
        | ValueView::Seq(..) => row.descalarize().clone(),
        _ => return Ok(()),
    };
    Err(RuntimeError::assignment_ro_typename(
        &crate::value::types::what_type_name(&refused),
        &crate::runtime::gist_value(&refused),
    ))
}

/// Refuse a store at `key` of an immutable `Map`, or below a key that it does
/// not have.
// Cost: O(1); O(e) for the message of a refusal, e = entries.
fn refuse_immutable_map(row: &Value, key: &Value, is_leaf: bool) -> Result<(), RuntimeError> {
    if !row.is_immutable_map() {
        return Ok(());
    }
    if !is_leaf {
        let has_key = matches!(row.descalarize().view(),
            ValueView::Hash(map) if map.contains_key(&key.to_string_value()));
        if has_key {
            return Ok(());
        }
        return Err(RuntimeError::new("Cannot modify an immutable Nil value").refusing(Value::NIL));
    }
    Err(crate::runtime::refuse_map_assignment(
        row.descalarize(),
        key,
    ))
}

/// Whether the assignment stores in `target` itself: a value that is no array
/// is a list of one below a positional subscript, so index 0 names it and any
/// other is out of range. Below an associative subscript a value that does
/// not do `Associative` dies.
// Cost: O(1).
fn assign_through_scalar(
    target: &Value,
    key: &Value,
    is_positional: bool,
) -> Result<bool, RuntimeError> {
    let plain = target.deref_container().into_descalarized();
    let is_scalar = crate::vm::vm_multidim_level_read::is_core_scalar(&plain);
    if !is_positional {
        return if is_scalar || matches!(plain.view(), ValueView::Array(..)) {
            Err(RuntimeError::new(format!(
                "Type {} does not support associative indexing.",
                crate::runtime::utils::value_type_name(&plain)
            )))
        } else {
            Ok(false)
        };
    }
    if !is_scalar && !matches!(plain.view(), ValueView::Hash(..)) {
        return Ok(false);
    }
    match crate::vm::vm_var_multidim_helpers::index_to_usize(key) {
        Some(0) => Ok(true),
        Some(i) => Err(RuntimeError::out_of_range(
            "Index",
            Value::int(i as i64),
            "0..0",
        )),
        None => Ok(false),
    }
}

/// Whether this descent level must be walked as an Associative: the
/// subscript was written `{...}` / `<...>` and the level is a Hash (or an
/// undefined slot that autovivifies to one). An Associative has no shape --
/// a semicolon subscript is a chain of nested keys -- so the key is
/// stringified and the missing level autovivifies to a Hash instead of the
/// Array an integer-looking key would otherwise create.
fn assoc_level(target: &Value, is_positional: bool) -> bool {
    assoc_level_impl(target, is_positional)
}

/// A freshly autovivified *intermediate* Associative level. Itemized for
/// the same reason `fresh_autoviv_container` itemizes a single-subscript
/// nested autoviv: the level lives in a Scalar element slot, so `.raku`
/// renders it `${...}` and it counts as one item in list context.
fn fresh_assoc_level() -> Value {
    Value::hash(ValueMap::default()).itemize_for_element_store()
}

/// A value stored at an Associative leaf lives in a Scalar container, so
/// it itemizes: `%h{1;2} = [1,2,3]` renders `${"2" => $[1, 2, 3]}`, the
/// same as the chained `%h{1}{2} = [1,2,3]`. Intermediate levels are left
/// alone -- `assoc_entry` already itemizes the ones it creates.
fn itemize_assoc_leaf(entry: &mut Value, is_leaf: bool) {
    if is_leaf {
        let v = std::mem::replace(entry, Value::NIL);
        *entry = v.itemize_for_element_store();
    }
}

/// Get (autovivifying) the nested Associative level `key` selects, so the
/// descent continues into a Hash rather than the Array an integer-looking
/// key would otherwise create.
fn assoc_entry<'a>(
    map: &'a mut crate::value::HashData,
    key: &Value,
    is_leaf: bool,
) -> &'a mut Value {
    // An object hash (`%h{Str:D; ...}`) files its first-dimension entries
    // by `.WHICH` and remembers the key object, as a one-dimension
    // subscript does.
    let k = if map.key_type.is_some() {
        let k = crate::runtime::utils::value_which_key(key);
        map.original_keys
            .get_or_insert_with(ValueMap::default)
            .insert(
                k.clone(),
                crate::vm::vm_var_assign_index_named::object_hash_key_value(key),
            );
        k
    } else {
        Value::hash_key_encode(key)
    };
    let entry = map
        .entry(k)
        .or_insert_with(|| Value::package(crate::symbol::wk::any()));
    if !is_leaf && matches!(entry.view(), ValueView::Nil | ValueView::Package(..)) {
        *entry = fresh_assoc_level();
    }
    entry
}

fn assoc_level_impl(target: &Value, is_positional: bool) -> bool {
    !is_positional
        && matches!(
            target.view(),
            ValueView::Hash(..) | ValueView::Nil | ValueView::Package(..)
        )
}

/// Ensure the target is a hash, converting from Nil/Any if necessary.
fn ensure_hash(target: &mut Value) {
    if matches!(target.view(), ValueView::Nil | ValueView::Package(..)) {
        *target = Value::hash_with_data(Value::hash_arc(ValueMap::default()));
    }
}

/// Ensure the target is an array with at least `min_size` elements.
fn ensure_array_size(target: &mut Value, min_size: usize) {
    if target
        .with_array_mut(|items, _| {
            if items.len() < min_size {
                let old_len = items.len();
                let items = crate::value::gc_data_mut(items);
                // A gap reads as the array's hole value -- its element
                // type object (`my Array @a; @a[1;0] = 1` leaves
                // `@a[0]` as `Array`), as the single-subscript store pads.
                let fill = items.array_hole_value();
                items.resize(min_size, fill);
                // The newly appended slots are unassigned gaps
                // (`ArrayData::hole_at`, ADR-0049 §1.6/§4 slice 5). An
                // array that never tracked gaps (`initialized: None`,
                // "bulk-constructed, no gaps") keeps that guarantee for
                // its pre-existing prefix by marking it explicitly, so
                // only the freshly grown tail reads as holes.
                if items.initialized.is_none() {
                    items.initialized = Some((0..old_len).collect());
                }
            }
        })
        .is_none()
        && matches!(target.view(), ValueView::Nil | ValueView::Package(..))
    {
        let mut items = Vec::with_capacity(min_size);
        items.resize(min_size, Value::package(crate::symbol::wk::any()));
        // A brand-new autovivified array/row: every slot is an
        // unassigned gap until a later multidim leaf write marks its
        // index (see `multi_dim_assign_scalar`'s `initialized.insert`).
        // The level lives in a Scalar element slot, so it itemizes like
        // the chained `@a[1][0]` autoviv (`fresh_autoviv_container`) and
        // the associative `fresh_assoc_level`.
        *target = Value::real_array_unassigned(items).itemize_for_element_store();
    }
}

/// The dimensions of `@a[1;**]` on the shaped array `target`: a `**` at the end
/// stands for `*` in every dimension that is left. Anywhere else it is an error.
// Cost: O(d), d = dimensions of the array.
fn open_last_dimension(target: &Value, mut dims: Vec<Value>) -> Result<Vec<Value>, RuntimeError> {
    let is_open = |dim: &Value| matches!(dim.view(), ValueView::HyperWhatever);
    let Some(at) = dims.iter().position(is_open) else {
        return Ok(dims);
    };
    if at + 1 < dims.len() {
        return Err(RuntimeError::new(
            "Only the last dimension of a subscript can take **",
        ));
    }
    dims.pop();
    let depth = crate::runtime::utils::shaped_array_shape(target).map_or(0, |shape| shape.len());
    while dims.len() < depth {
        dims.push(Value::WHATEVER);
    }
    Ok(dims)
}

/// What a read answers for an index that names no element: a `Failure` for a
/// negative one, else `Nil`. `is_computed` says that the index counts from the
/// end of its level.
// Cost: O(1).
fn negative_index_read(index: &Value, is_computed: bool) -> Value {
    let Some(index) = index.as_int().filter(|index| *index < 0) else {
        return Value::NIL;
    };
    if is_computed {
        return super::vm_var_index_ops::make_out_of_range_failure(index);
    }
    RuntimeError::out_of_range_failure("Index", Value::int(index), "0..^Inf")
}
