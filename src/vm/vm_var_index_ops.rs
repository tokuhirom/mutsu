use super::vm_range_subscript::{check_computed_positions, position_error, slice_position};
use super::*;
use crate::value::ValueMap;
use crate::value::container_lock::ContainerStructGuard;
use crate::value::value_buf::{buf_elems, buf_elems_in, buf_len_or_zero};

/// Whether a `Nil` read from `items` under `key` is the entry itself: the values of
/// a `*%h` are the arguments, not containers that read back their default.
// Cost: O(1).
fn holds_bare_nil(items: &crate::value::HashData, key: &str) -> bool {
    items.bare_values && items.contains_key(key)
}

impl Interpreter {
    /// The Failure a key subscript of `target` (a List or Array) answers, named
    /// as `.^name` names it: `List`, `Array[Int]`, a subclass (#19892).
    // Cost: as `.^name` of `target`.
    fn assoc_indexing_failure_of(&mut self, target: &Value) -> Value {
        let name = self
            .dispatch_caret_name(target)
            .map(|name| name.to_string_value())
            .unwrap_or_else(|_| crate::value::types::what_type_name(target));
        make_assoc_indexing_failure(&name)
    }

    /// What a several-key subscript (`(a => 1)<a b>`, `(a => 1){*}`) of a Pair
    /// answers: it reads as a one-pair Hash (#23068). `None` for any other
    /// target, and when `index` is one key or an endless Range.
    // Cost: O(k), k = keys.
    fn pair_key_slice(&mut self, target: &Value, index: &Value) -> Option<Value> {
        let (key, value) = match target.view() {
            ValueView::Pair(key, value) => (key.to_string(), value),
            ValueView::ValuePair(key, value) => (key.to_string_value(), value),
            _ => return None,
        };
        let keys = match index.view() {
            ValueView::Array(keys, _) => keys.to_vec(),
            ValueView::Whatever => return Some(Value::array(vec![value.clone()])),
            _ if index.is_range() && !crate::builtins::methods_0arg::is_infinite_range(index) => {
                crate::runtime::value_to_list(index)
            }
            _ => return None,
        };
        let value_of = |k: &Value| match k.to_string_value() == key {
            true => value.clone(),
            false => Value::NIL,
        };
        Some(Value::array(keys.iter().map(value_of).collect()))
    }

    /// The position that the code object on top of the stack answers for the
    /// array under it (`@a[*-1]`, `@a[-> $n { ... }]`), in its place. The code
    /// runs once, and what it throws, or a Failure it returns, propagates. A
    /// position no array has leaves the code for the read that refuses it.
    // Cost: O(1) plus one call of the code object, when there is one.
    fn array_position_on_top(&mut self) -> Result<(), RuntimeError> {
        let [.., target, index] = self.stack.as_slice() else {
            return Ok(());
        };
        let ValueView::Sub(data) = index.view() else {
            return Ok(());
        };
        let resolved = target.deref_container();
        let ValueView::Array(items, _) = resolved.view() else {
            return Ok(());
        };
        let data = data.clone();
        let len = {
            // Another thread may shrink the array; the code runs with nothing
            // held.
            let _structure =
                crate::value::container_lock::ContainerStructGuard::acquire_for(None, &resolved);
            items.len() as i64
        };
        let position = self.call_subscript_code_checked(&data, len)?;
        crate::vm::vm_var_ops::throw_if_failure(&position)?;
        let names_no_element = matches!(position.view(), ValueView::Int(at) if at < 0);
        if !names_no_element && let Some(top) = self.stack.last_mut() {
            *top = position;
        }
        Ok(())
    }

    /// A from-the-end subscript (`*-1`, `*-0`, `* div 2`) resolved against the
    /// array it addresses, for the CONTAINER-producing index paths (`:=` bind,
    /// `return-rw`, an `is rw` routine's subscript tail).
    ///
    /// Every rvalue index path already resolves a `WhateverCode` subscript
    /// against the subscripted value's length before using it
    /// ([`Interpreter::resolve_whatever_index_for_target`]); the two
    /// autovivifying paths did not, so `index_to_usize` saw an unconvertible
    /// `Sub` and fell through to a plain *read*. That made an `is rw` routine
    /// whose tail is a from-the-end subscript hand back the element's VALUE:
    /// `sub g(\c) is rw { return-rw c[*-1] }; g(@a) = 9` died with "Cannot
    /// modify an immutable Int", and `c[*-0]` — the append idiom `Crane::In`
    /// is built on (#7539) — silently wrote nowhere.
    ///
    /// Deliberately narrow, on three axes.
    ///
    /// Only a `WhateverCode` (`ValueView::Sub`), never a bare `Whatever`:
    /// `resolve_whatever_index_for_target` expands `*` to the full index list,
    /// which is a *slice* and has its own bind semantics further down. Only
    /// against an `Array`, because the length a from-the-end index is relative
    /// to is a positional one — a `WhateverCode` key into a Hash stays the key
    /// object it is. And only when the closure yields a single usable index:
    /// a `WhateverCode` subscript is just as often a whole SLICE
    /// (`$result[0..*-2]`, one closure returning a `Range`), which the arms
    /// below hand to the general subscript path unresolved. Substituting the
    /// evaluated `Range` there changed which fallback ran and broke
    /// `roast/S03-sequence/exhaustive.t`'s `test-seq` slices, so anything that
    /// is not a single non-negative `Int` — a `Range`, a list of indices — is
    /// handed back exactly as it arrived.
    fn resolve_whatever_container_index(&mut self, index: Value, resolved: &Value) -> Value {
        if !matches!(index.view(), ValueView::Sub(_))
            || !matches!(resolved.view(), ValueView::Array(..))
        {
            return index;
        }
        let candidate = self.resolve_whatever_index_for_target(index.clone(), Some(resolved));
        match candidate.view() {
            ValueView::Int(_)
                if crate::vm::vm_var_multidim_helpers::index_to_usize(&candidate).is_some() =>
            {
                candidate
            }
            _ => index,
        }
    }

    /// A `WhateverCode` position into a not-yet-vivified container
    /// (`return-rw c[*-0]` with `c` bound to a missing `%h<a>`) is computed
    /// against the empty Array the write will create, as rakudo does: the
    /// subscript then names one position and the deferred path can record it.
    // Cost: O(1) plus one call of the WhateverCode.
    fn resolve_whatever_index_on_undefined(
        &mut self,
        index: Value,
        target: &Value,
        is_positional: bool,
    ) -> Value {
        if !is_positional || !matches!(index.view(), ValueView::Sub(_)) {
            return index;
        }
        let base = match target.view() {
            ValueView::HashEntryRef { .. } => target.hash_entry_read(),
            ValueView::Scalar(inner) => inner.clone(),
            ValueView::ContainerRef(cell) => {
                let held = cell.load();
                if held.is_hash_entry_ref_value() {
                    held.hash_entry_read()
                } else {
                    held
                }
            }
            _ => target.clone(),
        };
        if !matches!(base.view(), ValueView::Nil | ValueView::Package(_)) {
            return index;
        }
        let empty = Value::array(Vec::new());
        let candidate = self.resolve_whatever_index_for_target(index.clone(), Some(&empty));
        match candidate.view() {
            ValueView::Int(_)
                if crate::vm::vm_var_multidim_helpers::index_to_usize(&candidate).is_some() =>
            {
                candidate
            }
            _ => index,
        }
    }

    /// Auto-vivifying index: creates intermediate Hash/Array entries and returns
    /// a `HashEntryRef` (hash) or a shared `ContainerRef` cell (array element) so
    /// that `:=` bind to nested elements works.
    /// Stack: [target, key] -> [HashEntryRef | ContainerRef]
    pub(super) fn exec_index_autovivify_op(
        &mut self,
        is_positional: bool,
    ) -> Result<(), RuntimeError> {
        self.lazy_index_on_top(|vm| vm.stack[vm.stack.len() - 2].clone(), !is_positional)?;
        if is_positional {
            self.positional_store_index_on_top(None)?;
        }
        let index = self.stack.pop().unwrap();
        let target = self.stack.pop().unwrap();

        // Resolve slot refs and Scalar containers to their underlying value for type dispatch.
        let resolved = match target.view() {
            ValueView::HashEntryRef { .. } => target.hash_entry_read(),
            ValueView::Scalar(inner) => inner.clone(),
            ValueView::ContainerRef(_) => target.deref_container(),
            _ => target.clone(),
        };
        let index = self.resolve_whatever_container_index(index, &resolved);

        // Junction autothreading: when indexing a hash with a junction key,
        // expand the junction and create a slot ref for each element. EXCEPT on an
        // *object hash* (typed keys, §3.3): there a Junction is a genuine key
        // object (e.g. a `classify` result keyed by Junctions), so it is looked up
        // by its `.WHICH`/encoding via the normal path below, not autothreaded.
        if let ValueView::Junction { kind, values } = index.view()
            && matches!(resolved.view(), ValueView::Hash(arc) if !arc.has_typed_keys())
        {
            let junction_values = values.clone();
            let mut results = Vec::with_capacity(junction_values.len());
            for val in junction_values.iter() {
                let key = Value::hash_key_encode(val);
                if let Some(slot_ref) = resolved.hash_autovivify_cell(&key) {
                    results.push(slot_ref);
                } else {
                    results.push(Value::NIL);
                }
            }
            self.stack.push(Value::junction(kind, results));
            return Ok(());
        }

        match resolved.view() {
            ValueView::Hash(_) => {
                let key = Value::hash_key_encode(&index);
                if let Some(slot_ref) = resolved.hash_autovivify_cell(&key) {
                    self.stack.push(slot_ref);
                } else {
                    self.stack.push(Value::NIL);
                }
            }
            ValueView::Array(..) => {
                // Positional autovivify: promote the element to a shared
                // `ContainerRef` cell (scalar leaf) or descend through the
                // shared inner Arc (container leaf).
                if let Some(idx) = crate::vm::vm_var_multidim_helpers::index_to_usize(&index) {
                    if let Some(slot_ref) = resolved.array_slot_ref(idx, false) {
                        self.stack.push(slot_ref);
                    } else {
                        self.stack.push(Value::NIL);
                    }
                } else {
                    // Fallback for non-integer index
                    self.stack.push(target);
                    self.stack.push(index);
                    return self.exec_index_op_with_positional(true);
                }
            }
            // If the target is Nil/Any (not yet vivified) inside a HashEntryRef,
            // create the container the subscript addresses — an Array for a
            // positional step, a Hash for an associative one — and vivify in it.
            _ if matches!(target.view(), ValueView::HashEntryRef { .. }) => {
                let slot_ref = match crate::vm::vm_var_deferred_token::positional_step(
                    &index,
                    is_positional,
                ) {
                    Some(idx) => {
                        let new_array = Value::real_array(Vec::new());
                        target.hash_entry_write(new_array.clone());
                        new_array.array_slot_ref(idx, false)
                    }
                    None => {
                        let key = Value::hash_key_encode(&index);
                        let new_hash = Value::hash(ValueMap::default());
                        target.hash_entry_write(new_hash.clone());
                        new_hash.hash_autovivify_cell(&key)
                    }
                };
                self.stack.push(slot_ref.unwrap_or(Value::NIL));
            }
            _ => {
                // Fallback: just do a normal index read. Must carry through the
                // real `is_positional` -- hardcoding `false` here made a `[...]`
                // autovivify-context read of a bare type object (`array[int]`
                // through a `:=` bind or list-literal element, which routes
                // through this fallback rather than the plain `Index` opcode)
                // misread as an *associative* subscript, which is
                // indistinguishable from `[...]` at this fallback for a target
                // this function does not otherwise special-case (#8295's
                // `is_positional` guard on the type-parameterization arms is
                // what turned this from harmless into wrong: before it, an
                // associative-vs-positional Package subscript parameterized
                // identically either way).
                self.stack.push(target);
                self.stack.push(index);
                return self.exec_index_op_with_positional(is_positional);
            }
        }
        Ok(())
    }

    /// The positions a bind-mode array slice selects: an explicit index list,
    /// or a range -- including one with `*`/WhateverCode endpoints
    /// (`@a[1..*-1]`, `@a[1..*]`), resolved against the array's length.
    // Cost: O(k), k = number of selected positions.
    fn bind_slice_positions(&mut self, index: &Value, array: &Value) -> Option<Vec<usize>> {
        if let Some(indices) = slice_bind_indices(index) {
            return Some(indices);
        }
        let len = match array.view() {
            ValueView::Array(items, _) => items.len(),
            _ => 0,
        };
        let index = self
            .resolve_generic_range_for_assign(index, len)
            .unwrap_or_else(|| index.clone());
        let index = self.resolve_whatever_index_for_target(index, Some(array));
        slice_bind_indices(&index)
            .or_else(|| crate::vm::vm_var_assign_typed::slice_indices_from_index(&index))
    }

    /// Lazy variant of IndexAutovivify: returns a HashEntryRef without creating
    /// the hash entry if it doesn't exist. Used for `:=` bind expressions
    /// so that `my $b := %h<a><b>` doesn't autovivify until assignment.
    pub(super) fn exec_index_autovivify_lazy_op(
        &mut self,
        terminal: bool,
        is_positional: bool,
    ) -> Result<(), RuntimeError> {
        self.exec_index_autovivify_lazy_op_raw_list_elem(terminal, is_positional, false)
    }

    /// [`OpCode::IndexTailElem`]: the element container for a receiver that
    /// has them, the plain value otherwise (#16919).
    // Cost: O(1) for a single index/key; O(k) for a slice, k = indices.
    pub(super) fn exec_index_tail_elem_op(
        &mut self,
        is_positional: bool,
    ) -> Result<(), RuntimeError> {
        if !is_positional && self.take_hash_entry() {
            return Ok(());
        }
        self.fetch_proxied_aggregate(1)?;
        if self.take_one_item_container(is_positional, true)? {
            return Ok(());
        }
        // A lazy-tailed array reifies what the subscript reads first
        // (ADR-19760), as on the general index path.
        if is_positional && let Some(at) = self.stack.len().checked_sub(2) {
            let (target, index) = (self.stack[at].clone(), self.stack[at + 1].clone());
            self.reify_array_for_index(&target, &index)?;
        }
        let has_elem_containers = self
            .stack
            .len()
            .checked_sub(2)
            .and_then(|at| self.stack.get(at))
            .is_some_and(|target| {
                // The receiver read raw (`tail_raw_receiver`): a deferred
                // entry token extends its path, and the cell of a variable
                // still holding `Any` roots one (#17953).
                match target.view() {
                    ValueView::HashEntryRef { .. } => return true,
                    ValueView::ContainerRef(cell) if cell.load().is_yet_to_fill() => {
                        return true;
                    }
                    _ => {}
                }
                let inner = target.deref_container();
                // A typed-key object hash and a native / shaped array check
                // their subscript on the plain read (`%h{'foo'}` on `%h{Int}`
                // and `@native[10]` die); keep that path for them.
                if self.hash_key_type(inner.descalarize()).is_some() {
                    return false;
                }
                match inner.view() {
                    ValueView::Array(..)
                        if crate::value::shaped_array::is_shaped_array(&inner)
                            || inner.native_container_type().is_some() =>
                    {
                        false
                    }
                    // A pseudo-stash is a snapshot of the pads it names: a
                    // miss is no entry to vivify, but `Nil` (6.c) or an
                    // `X::NoSuchSymbol` Failure (6.e), which the plain read
                    // answers.
                    // `%h[0]` is no entry either: a Hash is one item there.
                    ValueView::Hash(h) => {
                        !is_positional && h.declared_type.as_deref() != Some("PseudoStash")
                    }
                    // A Capture holds the containers of the arguments.
                    ValueView::Array(..) | ValueView::Capture { .. } => true,
                    ValueView::Instance { class_name, .. } => class_name == crate::sym!("Stash"),
                    _ => false,
                }
            });
        if has_elem_containers {
            self.exec_index_autovivify_lazy_op_raw_list_elem(true, is_positional, true)?;
            // A missing entry comes back as the deferred token: the block's
            // tail is the element's container, which vivifies the entry when
            // something writes through it (`my $c := { %h<a> }(); $c = 5`),
            // and reads as `Any` everywhere else (#17953).
            Ok(())
        } else {
            self.exec_index_op_with_positional(is_positional)?;
            // As `OpCode::Index` does: a native array's element view is read.
            self.decont_native_pos_ref_on_top()
        }
    }

    /// The element an unshaped immutable List has at a small `Int`, taken as
    /// it is stored: the answer of
    /// [`Self::exec_index_autovivify_lazy_op_raw_list_elem`] for the shape
    /// none of its other steps applies to. False, with the stack untouched,
    /// for anything else.
    // Cost: O(1).
    #[inline]
    fn take_raw_list_element(&mut self, may_be_proxy: bool) -> bool {
        let [.., target, index] = self.stack.as_slice() else {
            return false;
        };
        let Some(i) = index.as_int().and_then(|i| usize::try_from(i).ok()) else {
            return false;
        };
        let ValueView::Array(items, kind) = target.view() else {
            return false;
        };
        if !kind.is_immutable_list() || crate::value::shaped_array::is_shaped_array(target) {
            return false;
        }
        let Some(elem) = items.get(i).cloned() else {
            return false;
        };
        if !may_be_proxy && elem.is_proxy_value() {
            return false;
        }
        let below = self.stack.len() - 2;
        self.stack.truncate(below);
        self.stack.push(elem);
        true
    }

    /// [`Self::exec_index_autovivify_lazy_op`] told whether this subscript's
    /// consumer settles its own writability from the element it receives.
    ///
    /// `raw_list_elem` is set only by `OpCode::IndexAutovivifyLazyTerminal`, for
    /// a `my \a := ...` / `my $x := ...` declaration bind and for a `return-rw`
    /// operand (see that opcode's docs). It suppresses the scalar-leaf
    /// promotion when the container is an immutable `List`, so
    /// `my (\a, \b) := (5, 6); a = 10`, `my $x := (5, 6)[0]; $x = 10` and
    /// `sub g(\c) is rw { return-rw c[0] }; g((1, 2)) = 9` all die the way
    /// rakudo does instead of writing into a cell nothing else can see. An
    /// element that already IS a container is handed back untouched and stays
    /// writable, which is how `my (\a, \b) := ($x, $y)` aliases `$x`/`$y` and
    /// how an `is rw` routine still writes through a `List` that holds live
    /// cells (`take-rw`).
    pub(super) fn exec_index_autovivify_lazy_op_raw_list_elem(
        &mut self,
        terminal: bool,
        is_positional: bool,
        raw_list_elem: bool,
    ) -> Result<(), RuntimeError> {
        if terminal && is_positional && self.take_raw_list_element(raw_list_elem) {
            return Ok(());
        }
        if terminal
            && if is_positional {
                self.take_array_element_cell()
            } else {
                self.take_hash_entry()
            }
        {
            return Ok(());
        }
        self.fetch_proxied_aggregate(1)?;
        self.lazy_index_on_top(|vm| vm.stack[vm.stack.len() - 2].clone(), !is_positional)?;
        self.seq_subscript_on_top()?;
        if is_positional
            && terminal
            && let [.., target, index] = self.stack.as_slice()
            && matches!(target.view(), ValueView::LazyList(_))
        {
            let (target, index) = (target.clone(), index.clone());
            if let Some(cell) = self.lazy_list_element_cell(&target, &index)? {
                self.stack.truncate(self.stack.len() - 2);
                self.stack.push(cell);
                return Ok(());
            }
        }
        if !is_positional {
            self.aggregate_key_on_top();
            self.failure_key_on_top()?;
            self.hash_key_on_top_through_str()?;
        } else {
            self.array_position_on_top()?;
        }
        // `@l[4][0].push(1)` of a shorter `List`: there is no element to create.
        if !terminal
            && is_positional
            && let [.., target, index] = self.stack.as_slice()
            && super::vm_shaped_bounds::is_past_list(target, index)
        {
            self.stack.truncate(self.stack.len() - 2);
            self.stack.push(Value::NIL);
            return Ok(());
        }
        if self.take_one_item_container(is_positional, terminal)? {
            return Ok(());
        }
        // A Slip's elements are bound as a List's are (#23277).
        if terminal && raw_list_elem {
            self.slip_target_as_list(1);
        }
        // The raw element of an unshaped `List` at a plain non-negative `Int`
        // (`($A[4], $A[1])` building a List from a List parameter): what the
        // immutable-list arm below answers, without the receiver probes the
        // other shapes need (none of them can match a bare List and an Int).
        // A bare type object is no container either (`:type(CArray[Pointer])`
        // reads the type out of the list `OpCode::TypeNameSubscript` left).
        if terminal
            && let [.., target, index] = self.stack.as_slice()
            && let ValueView::Int(i) = index.view()
            && i >= 0
            && let ValueView::Array(items, kind) = target.view()
            && kind.is_immutable_list()
            && !crate::value::shaped_array::is_shaped_array(target)
            && (raw_list_elem
                || items
                    .get(i as usize)
                    .is_some_and(crate::vm::vm_type_subscript::is_type_object_form))
        {
            let elem = items.get(i as usize).cloned().unwrap_or(Value::NIL);
            let n = self.stack.len();
            self.stack.truncate(n - 2);
            self.stack.push(elem);
            return Ok(());
        }
        if is_positional
            && let [.., target, index] = self.stack.as_slice()
            && matches!(index.view(), ValueView::Sub(_))
        {
            let target = target.clone();
            self.place_whatever_capture_index(&target);
        }
        if terminal
            && let [.., target, index] = self.stack.as_slice()
            && let Some(elem) = Self::captured_element_reference(target, index, is_positional)
        {
            let n = self.stack.len();
            self.stack.truncate(n - 2);
            self.stack.push(elem);
            return Ok(());
        }
        // A `Buf` or a mutable QuantHash has no element cells (#23213). A Pair's
        // value and a named argument (`raw_list_elem` unset) hold no Proxy.
        if terminal
            && raw_list_elem
            && let Some(reference) = self.take_element_reference(is_positional)
        {
            self.stack.push(reference);
            return Ok(());
        }
        // They get a container of its own that writes the weight through.
        if terminal
            && !raw_list_elem
            && !is_positional
            && let [.., target, index] = self.stack.as_slice()
            && let Some(cell) = super::vm_quanthash_weight_source::weight_cell_of(target, index)
        {
            let n = self.stack.len();
            self.stack.truncate(n - 2);
            self.stack.push(cell);
            return Ok(());
        }
        // `f(k => $buf[0])` may write its `$k`. The container holds the
        // element's value; a write of it does not reach the Buf.
        if terminal
            && !raw_list_elem
            && is_positional
            && let [.., target, index] = self.stack.as_slice()
            && matches!(index.view(), ValueView::Int(_))
            && Self::is_mutable_buf(target)
        {
            self.exec_index_op_with_positional(true)?;
            if let Some(element) = self.stack.last_mut()
                && matches!(element.view(), ValueView::Int(_) | ValueView::Num(_))
            {
                *element = std::mem::replace(element, Value::NIL).into_container_ref();
            }
            return Ok(());
        }
        let index = self.stack.pop().unwrap();
        let target = self.stack.pop().unwrap();
        // `for @a.head(2)[0, 1]`: a slice of the Seq holds the containers the
        // Seq does, as a slice of a List does.
        let target = match target.view() {
            ValueView::Seq(body)
                if terminal
                    && raw_list_elem
                    && is_positional
                    && super::vm_subscript_invocant_ref::selects_a_slice(&index)
                    && (body.has_unread_pure_source() || body.holds_eager_elements()) =>
            {
                Value::array(body.to_vec())
            }
            _ => target,
        };
        // A Failure key is read here as on the plain subscript: a block's
        // tail `{ %h{$f} }` and a `:=` of `%h{$f}` throw too (#21140).
        let index = crate::vm::vm_var_ops::failure_subscript(index, is_positional)?;
        let index = if is_positional {
            self.itemized_as_single_subscript(index, true)?
        } else if Self::index_runs_str(&index) {
            // An object is the key its `.Str` names, as on the plain read.
            self.hash_key_through_user_str(&target, index)?
        } else {
            index
        };
        // An `is Array` / `is Hash` instance's elements live in its storage.
        let protocol = if is_positional { "AT-POS" } else { "AT-KEY" };
        let target = self
            .storage_behind_subscript(&target, is_positional, protocol)
            .unwrap_or(target);
        let index = self.resolve_whatever_index_on_undefined(index, &target, is_positional);
        let index = if is_positional {
            index
        } else {
            self.coerced_hash_index(&target, index)?
        };
        // A lazy-tailed Array reifies far enough for the index before the
        // deferred element container reads `items` (ADR-19760).
        if is_positional {
            self.reify_array_for_index(&target, &index)?;
        }

        // A typed-key object hash checks the key, and a shaped / native array
        // the bounds, on the plain read; the deferred container path below
        // never visits that check (`sub f() is rw { %h{'foo'} }` on `%h{Int}`).
        // Run the plain read first for those receivers and keep its error.
        if !lazy_index_selects_many(&index, is_positional) {
            let inner = target.deref_container();
            let checked = self.hash_key_type(inner.descalarize()).is_some()
                || (matches!(inner.view(), ValueView::Array(..))
                    && (crate::value::shaped_array::is_shaped_array(&inner)));
            if checked {
                self.stack.push(inner.descalarize().clone());
                self.stack.push(index.clone());
                self.exec_index_op_with_positional(is_positional)?;
                self.stack.pop();
            }
        }

        // A subscript that selects several elements (a slice, a `Junction`, a
        // `*`/`WhateverCode` not resolvable to one position) names no single
        // location, so the deferred-path walk below cannot describe it: a
        // missing-key step would record the whole list as one key. Decline to
        // the ordinary read, which slices/autothreads. An `Array` keeps its own
        // arms (a bound array slice promotes each element to a cell), which
        // settle a list index themselves. This is what lets a nested subscript
        // argument with a *computed* index (`g(%h{@k[$i]}<z>)`) be compiled in
        // container mode (#10044): only the run-time value can tell.
        if lazy_index_selects_many(&index, is_positional) {
            if raw_list_elem
                && terminal
                && let Some(slice) = Self::deferred_slice(&target, &index, is_positional)
            {
                self.stack.push(slice);
                return Ok(());
            }
            let resolved = target.deref_container().descalarize().clone();
            // An Array carrying a `postcircumfix:<[ ]>` candidate that accepts
            // this slice (an imported `CArray` one) is subscripted by that
            // routine, as the plain read does, not bound cell by cell (#16546).
            if raw_list_elem
                && terminal
                && !is_positional
                && let Some(cells) = self.hash_slice_cells(&resolved, &index)
            {
                self.stack.push(Value::array(cells).with_bound_slice_flag());
                return Ok(());
            }
            if !matches!(resolved.view(), ValueView::Array(..))
                || (raw_list_elem && starts_below_zero(&index))
                || (is_positional
                    && super::vm_subscript_invocant_ref::copies_native_slice(&resolved, &index))
                || (is_positional
                    && self.dispatch.lexical_postcircumfix_in_scope()
                    && !matches!(
                        crate::runtime::utils::value_type_name(&resolved),
                        "Array" | "List"
                    ))
            {
                self.stack.push(resolved);
                self.stack.push(index);
                self.exec_index_op_with_positional(is_positional)?;
                // At a terminal bind, a slice whose every selected element
                // is a live cell of the source (`f(%d<a>{'x', 'y'})` toward a
                // raw parameter) is a slice lvalue: flag it here, at its
                // producer, as `bound_slice_array` flags the other slices.
                if terminal
                    && let Some(top) = self.stack.last()
                    && let ValueView::Array(items, _) = top.view()
                    && !items.is_empty()
                    && items.iter().all(Value::is_container_ref)
                {
                    let top = self.stack.pop().unwrap_or(Value::NIL);
                    self.stack.push(top.with_bound_slice_flag());
                }
                return Ok(());
            }
        }

        let resolved = match target.view() {
            ValueView::HashEntryRef { .. } => target.hash_entry_read(),
            ValueView::Scalar(inner) => inner.clone(),
            // An EMPTY shared cell is a chain link whose container does not
            // exist yet — `array_slot_ref` promotes a fresh array hole to one,
            // and `GetLocalDeferred` hands it here whole in container mode
            // rather than dereferencing it to a bare `Any` with no way back to
            // the storage. Anchor a deferred path on the cell so the eventual
            // write creates the container the step asks for and stores it back
            // in the cell, keeping every alias of the element in sync.
            //
            // Gated on the cell being EMPTY. A cell promoted from a *scalar*
            // leaf (`my %h = a => 1; my $x := %h<a><b>`) holds real data:
            // rakudo raises "Cannot assign to an immutable value" on the write,
            // so falling through to the plain read below (a silent no-op) is
            // right, and replacing the `1` with a fresh Hash would not be.
            ValueView::ContainerRef(cell) if cell.load().is_yet_to_fill() => {
                // A position no array has (`$x["a"]`, `$x[-1]`) names no element
                // to create later: the read answers with its Failure.
                if is_positional
                    && matches!(index.view(), ValueView::Str(_) | ValueView::Int(_))
                    && crate::vm::vm_var_multidim_helpers::index_to_usize(&index).is_none()
                {
                    let held = cell.load();
                    self.stack.push(held);
                    self.stack.push(index);
                    return self.exec_index_op_with_positional(is_positional);
                }
                let step =
                    crate::vm::vm_var_deferred_token::deferred_path_step(&index, is_positional);
                self.stack.push(Value::hash_entry_ref(
                    crate::value::EntryRoot::Cell(cell.clone()),
                    vec![step],
                ));
                return Ok(());
            }
            // A scalar-rooted indexed bind may already have autovivified its
            // shared cell to hold a Hash or Array. Continue the lazy walk from
            // that inner container; leaving the cell wrapped sends the bind to
            // the non-container fallback and loses aliases between entries.
            ValueView::ContainerRef(cell) => cell.load(),
            _ => target.clone(),
        };
        // `my $r := @a[1..*-1][0]`: the step after the slice picks one of the
        // elements the closure's range selects.
        let index = if !terminal
            && is_positional
            && matches!(index.view(), ValueView::Sub(_))
            && matches!(resolved.view(), ValueView::Array(..))
        {
            self.resolve_whatever_index_for_target(index, Some(&resolved))
        } else {
            self.resolve_whatever_container_index(index, &resolved)
        };
        // A slice before another subscript is the List of its elements'
        // containers, one of which that subscript picks.
        if !terminal
            && is_positional
            && matches!(resolved.view(), ValueView::Array(_, kind) if !kind.is_immutable_list())
            && super::vm_subscript_invocant_ref::selects_a_slice(&index)
        {
            self.stack.push(resolved.clone());
            self.stack.push(index.clone());
            if let Some(slice) = self.take_subscript_slice_cells(true, false) {
                self.stack.push(slice);
                return Ok(());
            }
            self.stack.truncate(self.stack.len() - 2);
        }

        match resolved.view() {
            ValueView::Hash(ref map) => {
                // An object hash (`my %h{Any}`) stores `.WHICH`-encoded keys, so
                // the subscript has to be encoded the same way to find the entry
                // — exactly as the read and `:p`/`:kv` paths already do. Encoding
                // it as a plain string instead made every `:=` bind to an
                // object-hash element miss and hand back `Any`
                // (`my %h{Any}; %h{Int} = IntStr; my $t := %h{Int}`).
                let key = if map.key_type.is_some() {
                    let which = crate::runtime::utils::value_which_key(&index);
                    // A missing key comes back as a deferred entry token that
                    // carries only the `.WHICH` string, so record the key
                    // object now: the write through the token stores under
                    // that string, and `original_keys` is what maps it back to
                    // the key (`sub f($k) is rw { %h{$k} }; f(1) = 2` on a
                    // `my %h{Int}` is keyed by `1`, not `"Int|1"`, #10811).
                    if !map.map.contains_key(&which) {
                        resolved.hash_record_original_key(&which, &index);
                    }
                    which
                } else {
                    Value::hash_key_encode(&index)
                };
                // Phase 2 Stage 1: promote an existing scalar leaf to a shared
                // `ContainerRef` cell so deep `%h<a><b>` binds survive COW; an
                // intermediate container keeps a lazy HashEntryRef, and a missing
                // key stays lazy (no entry created). When `terminal` (outermost
                // bind subscript), promote a container-valued leaf to a cell too.
                if resolved.is_immutable_map() && !map.map.contains_key(&key) {
                    // An immutable Map answers `Nil` for a missing key, and
                    // nothing can later autovivify it: `my $x := %map<z>` binds
                    // that `Nil`, not a deferred entry that reads back as `Any`.
                    self.stack.push(Value::NIL);
                } else if resolved.is_immutable_map() {
                    // An immutable Map has no writable slot to alias, and
                    // promoting one rewrites the published, thread-shared
                    // node in place (#17149): bind the element's value.
                    let value = match map.map.get(&key) {
                        Some(v) => v.clone(),
                        None => Value::NIL,
                    };
                    self.stack.push(value);
                } else if terminal
                    && raw_list_elem
                    && map.bare_values
                    && let Some(value) = map.map.get(&key)
                {
                    // An entry of a `*%o` is the argument itself, a container
                    // only when the caller passed one (#23284).
                    self.stack.push(value.clone());
                } else if let Some(slot_ref) = resolved.hash_slot_ref(&key, terminal) {
                    self.stack.push(slot_ref);
                } else {
                    self.stack.push(Value::NIL);
                }
            }
            // Terminal bind index into an Array leaf: promote the element to a
            // shared `ContainerRef` cell (container-valued leaves included).
            // A single `List` element whose own writability is what the
            // consumer sees: hand back the raw element rather than promoting it
            // (see the doc comment above).
            // A reified `Seq` (a `.map` result whose block ended in a
            // subscript holds the source's live cells, #16919): a bind hands
            // out the stored cell, as the `Array` arm does, so
            // `my $x := $seq[0]; $x = 9` writes through (#17063).
            ValueView::Seq(ref body)
                if terminal
                    && crate::vm::vm_var_multidim_helpers::index_to_usize(&index).is_some()
                    && !body.is_consumed() =>
            {
                let body = std::sync::Arc::clone(body);
                let idx = crate::vm::vm_var_multidim_helpers::index_to_usize(&index).unwrap_or(0);
                body.mark_cache_requested();
                if body.needs_touch() {
                    self.reify_seq_body_prefix(&body, idx + 1)?;
                }
                let elem = body.live_generation().get(idx).cloned();
                match elem {
                    Some(v) if v.is_container_ref() => self.stack.push(v),
                    _ => {
                        self.stack.push(resolved.clone());
                        self.stack.push(index);
                        return self.exec_index_autovivify_op(is_positional);
                    }
                }
            }
            ValueView::Array(ref items, kind)
                if terminal
                    && kind.is_immutable_list()
                    && crate::vm::vm_var_multidim_helpers::index_to_usize(&index).is_some_and(
                        |idx| raw_list_elem || !items.get(idx).is_some_and(Value::is_proxy_value),
                    ) =>
            {
                let idx = crate::vm::vm_var_multidim_helpers::index_to_usize(&index).unwrap();
                self.stack
                    .push(items.get(idx).cloned().unwrap_or(Value::NIL));
            }
            ValueView::Array(..) if terminal => {
                if let Some(idx) = crate::vm::vm_var_multidim_helpers::index_to_usize(&index) {
                    let row = crate::value::shaped_array::shaped_array_row(&resolved, idx);
                    if let Some(slot_ref) = row.or_else(|| resolved.array_slot_ref(idx, true)) {
                        self.stack.push(slot_ref);
                    } else {
                        self.stack.push(Value::NIL);
                    }
                } else if let ValueView::Array(items, kind) = resolved.view()
                    && kind.is_immutable_list()
                    && let Some(indices) = self.bind_slice_positions(&index, &resolved)
                {
                    // A slice of a List holds what the List does: a container
                    // only where the List has one.
                    let elements: Vec<Value> = indices
                        .into_iter()
                        .map(|idx| items.get(idx).cloned().unwrap_or(Value::NIL))
                        .collect();
                    let containers = elements.iter().all(Value::is_container_ref);
                    let slice = Value::array(elements);
                    self.stack.push(if containers {
                        slice.with_bound_slice_flag()
                    } else {
                        slice
                    });
                } else if let Some(indices) = self.bind_slice_positions(&index, &resolved) {
                    // Bound array SLICE (`@slice := @array[1,2]`): promote each
                    // indexed element to a shared cell (same mechanism as the
                    // single-index case above) and hand back a plain Array
                    // holding those cells. Its OWN fixed length becomes the
                    // slice's arity — a later whole-array assignment writes
                    // through each cell bounded by that length, discarding
                    // extra RHS values (raku's bound-slice semantics).
                    let cells = indices
                        .into_iter()
                        .map(|idx| {
                            // An out-of-range index is a deferred entry token.
                            // Array reads and bound-slice assignment both handle
                            // it, preserving the source array until first write.
                            let slot = resolved.array_slot_ref(idx, true).unwrap_or(Value::NIL);
                            if matches!(slot.view(), ValueView::HashEntryRef { .. }) {
                                slot.into_container_ref()
                            } else {
                                slot
                            }
                        })
                        .collect();
                    self.stack.push(Value::bound_slice_array(cells));
                } else {
                    self.stack.push(resolved.clone());
                    self.stack.push(index);
                    // A list among the indices: `for @a[(0, 1), 2] { .[0]++ }`.
                    if let Some(slice) = self.take_subscript_slice_cells(is_positional, true) {
                        self.stack.push(slice);
                        return Ok(());
                    }
                    return self.exec_index_autovivify_op(is_positional);
                }
            }
            // An item of a List that is no container does not become one because
            // a further subscript follows: `k => $l[1][0]` names the item.
            ValueView::Array(ref items, kind)
                if kind.is_immutable_list()
                    && crate::vm::vm_var_multidim_helpers::index_to_usize(&index)
                        .and_then(|idx| items.get(idx))
                        .is_some_and(is_bare_item) =>
            {
                let item = crate::vm::vm_var_multidim_helpers::index_to_usize(&index)
                    .and_then(|idx| items.get(idx).cloned());
                self.stack.push(item.unwrap_or(Value::NIL));
            }
            // An intermediate step PAST THE END of a mutable array is the
            // array twin of a missing hash key: hand back the deferred token
            // (`array_slot_ref`'s terminal arm), which the next step extends,
            // instead of growing the array for a level that may never be
            // written. `my @a; my $x := @a[1][2]` — or a nested subscript
            // argument bound by a `\x` parameter that only reads it — leaves
            // `@a` empty, as in rakudo; the first write walk-creates the path.
            ValueView::Array(ref items, kind)
                if matches!(
                    kind,
                    crate::value::ArrayKind::Array | crate::value::ArrayKind::ItemArray
                ) && crate::vm::vm_var_multidim_helpers::index_to_usize(&index)
                    .is_some_and(|idx| idx >= items.len()) =>
            {
                let idx = crate::vm::vm_var_multidim_helpers::index_to_usize(&index).unwrap();
                match resolved.array_slot_ref(idx, true) {
                    Some(token) => self.stack.push(token),
                    None => self.stack.push(Value::NIL),
                }
            }
            // When resolved is an Array (e.g. reached through a HashEntryRef),
            // descend via the non-lazy autoviv op so nested binding like
            // `$struct[1]<key><subkey>[1]` works (it promotes the element to a
            // shared `ContainerRef` cell).
            ValueView::Array(..) => {
                self.stack.push(resolved.clone());
                self.stack.push(index);
                return self.exec_index_autovivify_op(is_positional);
            }
            // When the target is a HashEntryRef pointing to a non-existent key
            // (resolved to Any/Nil), in lazy mode extend its `path` by one step so
            // the deferred bind autovivifies the full path on write. The step
            // records the subscript's shape, so a positional link walk-creates
            // an Array (`%h<g>[0] = 'x'` is `{:g($["x"])}`, not `{"0" => "x"}`).
            _ if matches!(target.view(), ValueView::HashEntryRef { .. }) => {
                let step =
                    crate::vm::vm_var_deferred_token::deferred_path_step(&index, is_positional);
                let ValueView::HashEntryRef { root, path, .. } = target.view() else {
                    unreachable!()
                };
                let root = root.clone();
                let mut path = path.clone();
                path.push(step);
                self.stack.push(Value::hash_entry_ref(root, path));
            }
            _ => {
                // Fallback to normal autovivify for non-hash targets
                self.stack.push(target);
                self.stack.push(index);
                return self.exec_index_autovivify_op(is_positional);
            }
        }
        Ok(())
    }

    /// Build the value for a positional slice of an array `source`. A slice of a
    /// native typed array (e.g. `array[num]`) preserves the native element type,
    /// returning a fresh native array; slices of ordinary arrays decontainerize to
    /// a `List` (real-array kind) or `Seq` (non-real kind), matching Raku.
    pub(super) fn slice_result_value(&mut self, source: &Value, items: Vec<Value>) -> Value {
        if let Some(meta) = self.types.container_type_metadata(source)
            && crate::runtime::native_types::is_native_array_element_type(&meta.value_type)
        {
            let result = Value::real_array(items);
            let result = self.tag_container_metadata(result, meta);
            return result;
        }
        match source.view() {
            // A positional slice of any positional array — `[1,2,3]`, the List
            // `(1,2,3)`, an itemized `$(1,2,3)`/`$[1,2,3]`, or a lazy array —
            // decontainerizes to a `List` in Raku, NOT a `Seq`
            // (`(1,2,3)[1,2].WHAT` is `List`). Only a genuine `Seq` source (or
            // other non-array iterable) slices to a `Seq`.
            ValueView::Array(..) => Value::array(items),
            _ => Value::seq(items),
        }
    }

    /// Whether the class behind `target` (an instance, or the instance a mixin
    /// wraps) declares its own `AT-POS`.
    // Cost: O(1) amortized, memoized class probes.
    fn sequence_declares_at_pos(&mut self, target: &Value) -> bool {
        let inner = match target.view() {
            ValueView::Mixin(inner, _) => (**inner).clone(),
            _ => target.clone(),
        };
        match inner.view() {
            ValueView::Instance { class_name, .. } => {
                self.has_user_method_including_role(class_name.as_str(), "AT-POS")
            }
            _ => false,
        }
    }

    /// Whether `target` is an instance whose class declares its own `AT-POS`.
    // Cost: O(1) registry lookup.
    pub(super) fn is_user_at_pos_instance(&mut self, target: &Value) -> bool {
        match target.view() {
            ValueView::Instance { class_name, .. } => {
                self.has_user_method_including_role(class_name.as_str(), "AT-POS")
            }
            _ => false,
        }
    }

    /// `.elems` of a subscripted instance or mixin, for resolving a WhateverCode
    /// index: a `does Sequence` class's is its iterator's (the delegate), any
    /// other is its own `elems` method.
    // Cost: O(n) for a Sequence class (drains its iterator), n = elements; else the method's.
    pub(super) fn subscripted_elems(&mut self, target: &Value) -> i64 {
        let elems = self
            .try_sequence_role_delegate(target, crate::sym!("elems"), &[])
            .and_then(Result::ok)
            .or_else(|| {
                self.try_compiled_method_or_interpret(target.clone(), "elems", vec![])
                    .ok()
            });
        elems.map_or(0, |value| crate::runtime::to_int(&value).max(0))
    }

    /// Evaluate a `WhateverCode` subscript (`*-1`, `*-3`, `* div 2`) against the
    /// container's element count, or `None` when the index is not one.
    ///
    /// The closure's own parameters are bound to `len` — that is what `*` means
    /// in subscript position — and it runs in its captured environment. Every
    /// subscript path that has to resolve a `*` index reads this one function:
    /// the single-dimension slice walk below, the multi-dimension walk
    /// (`resolve_whatever_code_index`, which adds numeric coercion around it),
    /// and ADR-0067's subscript-receiver producer.
    pub(crate) fn eval_whatever_code_index(&mut self, idx: &Value, len: i64) -> Option<Value> {
        // An item of a list of indices can be the container of a `&` variable.
        let held = idx.is_container_ref().then(|| idx.deref_clone());
        let ValueView::Sub(data) = held.as_ref().unwrap_or(idx).view() else {
            return None;
        };
        Some(self.call_subscript_code(&data, len))
    }

    /// The element `@a[$i]` reads when nothing about the subscript is unusual,
    /// or `None` when anything at all is (which sends the read down the general
    /// path below, unchanged).
    ///
    /// WHY THIS EXISTS (issue #8308). `exec_index_op_with_positional` is a
    /// ~2,200-line funnel: before it reaches the `(Array, Int)` arm that does
    /// the actual read it runs some forty `Value::view()` probes for Proxy,
    /// Scalar, ContainerRef, HashEntryRef, Junction (target *and* index), enum
    /// and Bool index coercion, a user `postcircumfix:<[ ]>` candidate, a
    /// not-yet-reified Seq, an object-hash key type, a QuantHash coercion key,
    /// `^parameterize`, and the one-element-list rule — and then builds a
    /// throwaway `Value::array_with_kind` just to ask `typed_container_default`
    /// for a default the in-range read never uses. Measured on a 400k-iteration
    /// loop that differs from its twin only by the subscript, one `@a[$i]` cost
    /// **2,241 simulated instructions** and ~330 ns against rakudo's ~39 ns.
    ///
    /// None of that preamble can change the answer for the shape handled here,
    /// so it is skipped rather than made cheaper. The guards are deliberately
    /// conservative — a plain non-negative `Int` into a plain `List`/`Array`
    /// carrying no element type, no `is default(...)`, and no native backing,
    /// answering an element that is itself an ordinary value. A real `Array`
    /// also answers a hole and an out-of-range index (both its `Any` element
    /// default) and a `:=`-bound element cell holding an ordinary value, which
    /// is all `resolve_array_entry` does with them there (#17429). Anything
    /// else (a `List` hole or out-of-range index, a deferred bind token, a
    /// cell holding a `Proxy`, a shaped or itemized array) falls through, so
    /// the general path stays the single definition of every edge case.
    ///
    /// The stack is only *peeked*; the caller pops exactly when this answers
    /// `Some`, so a `None` leaves the operand stack untouched.
    // Cost: O(1) (an `Int` read of a plain array).
    #[inline]
    pub(super) fn index_fast_path_element(&self, is_positional: bool) -> Option<Value> {
        // The core-subscript re-entry guard means this dispatch is not an
        // ordinary one, so leave it to the general path (which also has to
        // CLEAR the flag — this helper never touches it).
        if self.dispatch.skip_postcircumfix_overload {
            return None;
        }
        let n = self.stack.len();
        if n < 2 {
            return None;
        }
        // `%h{...}` obeys different rules (no index numification, key
        // encoding), so it has its own twin below.
        let elem = if is_positional {
            Self::plain_positional_element(&self.stack[n - 2], &self.stack[n - 1]).or_else(|| {
                self.lazy_match_positional_element(&self.stack[n - 2], &self.stack[n - 1])
            })
        } else {
            hash_fast_path_element(&self.stack[n - 2], &self.stack[n - 1])
        }?;
        // A user `postcircumfix:<[ ]>`/`<{ }>` candidate (`Int @a, Int $p`)
        // outranks the CORE subscript for the arrays and hashes it accepts:
        // leave the read to the general path, which resolves it.
        if self.user_subscript_routine_may_answer(is_positional)
            && !(is_positional
                && self.plain_list_skips_user_subscript(&self.stack[n - 2]) == Some(true))
        {
            return None;
        }
        Some(elem)
    }

    /// The positional half of [`Self::index_fast_path_element`] on an explicit
    /// (target, index) pair: also what the core subscript routine behind a
    /// builtin `.AT-POS` answers first (`Interpreter::core_subscript`), since
    /// the overload-suppression flag that routine sets only concerns the user
    /// candidates this shape never consults.
    // Cost: O(1) (an `Int` read of a plain array).
    #[inline]
    pub(crate) fn plain_positional_element(target: &Value, index: &Value) -> Option<Value> {
        let ValueView::Int(i) = index.view() else {
            return None;
        };
        // A lazy Match is no Array, and viewing it would build the
        // attribute map it defers (`$/[0]`, `$0`, in every action method).
        if i < 0 || target.is_lazy_match_value() {
            return None;
        }
        let (items, kind) = match target.view() {
            ValueView::Array(items, kind) => (items, kind),
            ValueView::Capture { positional, .. } => {
                return crate::vm::vm_index_capture::plain_capture_element(positional, i);
            }
            _ => return None,
        };
        // Another thread's `push`/`shift` can be restructuring the node; read
        // under its stripe (ADR-0068, #13016). One relaxed load until a second
        // mutator thread exists.
        let _structure =
            crate::value::container_lock::ContainerStructGuard::acquire_for(None, target);
        items.plain_positional_read(kind, i)
    }

    /// Throw the first Failure among the elements that `target[index]:adverb`
    /// addresses in a fatal scope, when the subscript is a slice (#23331).
    // Cost: O(k), k = the addressed elements (read once more).
    pub(crate) fn throw_slice_failure(
        &mut self,
        target: &Value,
        index: &Value,
    ) -> Result<(), RuntimeError> {
        if !matches!(index.view(), ValueView::Whatever)
            && !super::vm_hyper_method_ops::hyper_subscript_index_is_slice(index)
        {
            return Ok(());
        }
        self.stack.push(target.clone());
        self.stack.push(index.clone());
        self.exec_index_op_with_positional(true)?;
        let failure = self.slice_failure_error();
        self.stack.pop();
        failure.map_or(Ok(()), Err)
    }

    /// Throw for a positional subscript that is no `Int`: `@a[Inf]`, or a Range
    /// that starts at `-Inf` and so has no first index (`@a[*..2]`).
    // Cost: O(1), O(k) for a list of k indices.
    pub(crate) fn refuse_no_int_index(&self, index: &Value) -> Result<(), RuntimeError> {
        crate::builtins::range_bounds_int::no_int_index_failure(index)
            .and_then(|failure| self.failure_to_runtime_error(&failure, true))
            .map_or(Ok(()), Err)
    }

    // Cost: O(1) for a single `Int` index (a `*-1` WhateverCode index is one closure
    // call on `.elems`, also O(1)); O(k) for a slice, k = indices (the result copies
    // only the addressed elements, not the array).
    pub(crate) fn exec_index_op_with_positional(
        &mut self,
        is_positional: bool,
    ) -> Result<(), RuntimeError> {
        // #8308: the ordinary `@a[$i]` read, answered without walking the
        // general path's preamble. See `index_fast_path_element`.
        if let Some(elem) = self.index_fast_path_element(is_positional) {
            self.stack.truncate(self.stack.len() - 2);
            self.stack.push(elem);
            return Ok(());
        }
        // `$buf[$i]` (`vm_buf_lane`).
        if is_positional && let Some(elem) = self.buffer_element_lane() {
            self.stack.push(elem);
            return Ok(());
        }
        // An object with its own accessor (`vm_user_object_subscript_lane`).
        if let Some(answer) = self.user_object_subscript_lane(is_positional) {
            self.stack.push(answer?);
            return Ok(());
        }
        // `$list[a..b]` of plain values (`vm_index_range_slice.rs`).
        if is_positional && let Some(items) = self.index_fast_path_range_slice() {
            self.stack.pop();
            let target = self.stack.pop().unwrap_or(Value::NIL);
            let result = self.slice_result_value(&target, items);
            self.stack.push(result);
            return Ok(());
        }
        // A hyper or race sequence is subscripted through its elements.
        if is_positional && self.stack.len() >= 2 {
            let at = self.stack.len() - 2;
            let target = self.stack[at].descalarize();
            if target.holds_seq_body() && !target.is_seq_value() {
                let target = target.clone();
                self.read_hyper_seq(&target, crate::value::HyperRead::Cache)?;
            }
            if let Some(list) = crate::runtime::methods_hyper_seq_rows::hyper_seq_as_list(
                self.stack[at].descalarize(),
            ) {
                self.stack[at] = list;
            }
        }
        // `skip_postcircumfix_overload` is set by the CORE subscript routine
        // (what `&postcircumfix:<[ ]>` resolves to) so that a user candidate
        // delegating back to it does not re-enter itself. Take it here, before
        // any early return, so the suppression covers exactly this dispatch and
        // never leaks onto a later, unrelated subscript.
        let core_subscript_call = std::mem::take(&mut self.dispatch.skip_postcircumfix_overload);
        // `C[T]` with both operands type objects, parameterized before by the
        // class's `^parameterize` (`CArray[num64]`): the type it built, as the
        // `^parameterize` arm below answers from the same memo.
        let names_type = std::mem::take(&mut self.dispatch.type_name_subscript);
        if names_type && let Some(ty) = self.remembered_type_parameterization() {
            self.stack.truncate(self.stack.len() - 2);
            self.stack.push(ty);
            return Ok(());
        }
        let mut index = self.stack.pop().unwrap();
        // Aggregate parameters bind their elements through shared scalar cells.
        // A cell can therefore reach a later subscript as the index itself
        // (`sub f(@s) { $x[@s] }`), but AT-POS dispatch expects the cell's value.
        // Decontainerize this read-only index here, just as the target path
        // below does for a ContainerRef receiver.
        if matches!(index.view(), ValueView::ContainerRef(_)) {
            index = index.deref_container();
        }
        // A bound `Proxy` index is read by value (#12782).
        index = self.fetch_proxy_operand(index)?;
        index = self.itemized_seq_subscript(index)?;
        // A type takes its arguments as they are (`R[%h]`).
        if !self.stack.last().is_some_and(Value::is_package_value) {
            index = if is_positional {
                if crate::vm::vm_var_ops::is_type_object_index(&index) {
                    let target = self.stack.last().cloned();
                    self.refuse_undefined_index(&index, target.as_ref(), None)?;
                }
                self.refuse_no_int_index(&index)?;
                self.converted_subscript(index)?
            } else {
                crate::vm::vm_positional_index_key::hash_key_slice(index)
            };
        }
        // A Failure used as the index (`@a[1 div 0]`) sinks here like any
        // other read of it; a handled one keys by its `.Str`
        // (`my $k = @a.shift; $k ?? ... !! ...; %h{$k}`).
        index = crate::vm::vm_var_ops::failure_subscript(index, is_positional)?;
        // An object used as a QuantHash / object-hash key is keyed by its
        // `.WHICH` (a user `WHICH`, also one a HOW added): resolve it first.
        if matches!(index.view(), ValueView::Instance { .. }) {
            self.warm_which_identity(&index);
        }
        // A role-mixed Array used as a positional slice keeps its Mixin
        // wrapper for method dispatch, but the wrapper is transparent when it
        // supplies the slice indices (`self[@subgrid.flip: ...]`).  Expose the
        // underlying aggregate before the Array-slice arms below inspect the
        // index shape.
        while let ValueView::Mixin(inner, _) = index.view() {
            let inner = inner.as_ref().clone();
            if !matches!(
                inner.view(),
                ValueView::Array(..) | ValueView::Seq(..) | ValueView::Slip(_)
            ) {
                break;
            }
            index = inner;
        }
        // An object's own `AT-POS` is handed an `Int` as it was written.
        let as_written = (is_positional
            && crate::vm::vm_positional_index_key::is_int_as_written(&index))
        .then(|| index.clone());
        // A positional subscript numifies an allomorph (`@a[<1>]`, an `IntStr`
        // from `:top<1>` or a `<...>` word list): its numeric part addresses
        // the slot, as it does for a hash key's Str part below.
        if is_positional
            && let ValueView::Mixin(inner, mixins) = index.view()
            && crate::value::types::allomorph_type_name(inner, mixins).is_some()
        {
            index = inner.as_ref().clone();
        }
        // Any other `Int`-valued mixin (`1 but R`) addresses its slot by the
        // integer it wraps, exactly as the allomorph above does.
        if is_positional
            && let ValueView::Mixin(inner, _) = index.view()
            && inner.as_int().is_some()
        {
            index = inner.as_ref().clone();
        }
        // An instance of a user `is Int` subclass (`class NotFound is Int`,
        // `nqp::box_i($i, NotFound)`) addresses its slot by its Int payload,
        // whatever its own `.defined` says.
        if is_positional
            && let Some(payload) = crate::value::numeric_payload::numeric_subclass_payload(&index)
            && payload.as_int().is_some()
        {
            index = payload;
        }
        // ADR-0058: a slice index can be a not-yet-run `.map`/`.grep` Seq
        // (`@f[(^$n).grep({...})]`, Text::CSV's fragment selector), and every
        // reader below takes its elements through pure code -- so the slice
        // addressed NO slots and answered `()`. Tag-probed, so every other
        // subscript shape pays one relaxed check.
        self.reify_map_grep_seq(&index)?;
        // A plain `gather` index (`@a[gather { take 1; take 2 }]`) holds only an
        // empty seed until it is pulled (ADR-11678): run it the same way.
        self.reify_gather_seq(&index)?;
        self.pull_seqs_of_subscript(&index)?;
        if is_positional && matches!(index.view(), ValueView::Seq(_)) {
            index = self.object_subscript(index)?;
        }
        // A Range with an endpoint object doing `Real` lists through the
        // object's `.Bridge`, as the subscripted target (`(^$obj)[1]`) and as
        // a slice index (`@a[^$obj]`) (#20925).
        if is_positional {
            if Self::is_object_endpoint_range(&index)
                && let Some(items) = self.object_endpoint_range_list(&index)?
            {
                index = items;
            }
            if let Some(target) = self.stack.last()
                && Self::is_object_endpoint_range(target)
            {
                let target = target.clone();
                if let Some(items) = self.object_endpoint_range_list(&target)?
                    && let Some(slot) = self.stack.last_mut()
                {
                    *slot = items;
                }
            }
        }
        // An *itemized* list/Range used as a subscript (`@a[$(7,8,9)]`,
        // `@a[my $ = ^2]`) is a SINGLE subscript, not a slice: itemization makes
        // it one item. (A bare `@a[7,8,9]` / `@a[^2]` is still a slice.)
        //
        // Only a POSITIONAL one numifies, to the itemized list's element count
        // (`$(7,8,9).Int == 3`). A HASH subscript keeps the value itself as the
        // key: `%c{"1 2"} = "y"; my $s = $(1, 2); %c{$s}` is `"y"` in raku.
        // Numifying it there looked up the element COUNT, so the read never
        // found what the matching write had stored.
        if is_positional {
            if let ValueView::Scalar(inner) = index.view()
                && inner.is_range()
            {
                index = Self::itemized_range_index(inner)?;
            } else if let ValueView::Scalar(inner) = index.view()
                && matches!(inner.view(), ValueView::Array(..))
            {
                let n = crate::runtime::utils::value_to_list(inner).len() as i64;
                index = Value::int(n);
            } else if let ValueView::Array(items, crate::value::ArrayKind::ItemList) = index.view()
            {
                index = Value::int(items.len() as i64);
            }
        } else if matches!(
            index.view(),
            ValueView::Array(
                _,
                crate::value::ArrayKind::ItemList
                    | crate::value::ArrayKind::ItemArray
                    | crate::value::ArrayKind::ItemShaped
            )
        ) {
            // A HASH subscript keeps the itemized value as ONE key, normalized
            // to the same `Scalar` wrapper the assign / `:exists` / `:delete`
            // paths use — so all four agree on the key, and on its `.WHICH` for
            // an object hash.
            index = Value::scalar(index.clone());
        }
        // A lazy-tail Slip (`(1..*).Slip`) is indexed as the lazy list it
        // reifies from (#13117).
        let mut target = Self::lazy_slip_receiver(self.stack.pop().unwrap(), "AT-POS");
        // A subscript decontainerizes its invocant, so a `Proxy` receiver is
        // FETCHed and the subscript addresses what it FETCHes to. This is
        // reachable since #7748: an `is rw` `AT-POS`/`AT-KEY` now hands its
        // `Proxy` back as a container, so a chained subscript (`$xml[1][0]`,
        // XML::Element's shape) arrives here holding the `Proxy` itself —
        // without the FETCH the second subscript indexed the container as if
        // it were a one-element list. Tag-probed, so an ordinary subscript
        // pays one relaxed check.
        if target.is_proxy_value() {
            target = loan_env!(self, auto_fetch_proxy(&target))?;
        }
        // A slice by strings (`(^10)["1", "2"]`) names elements by number; an
        // object's own `AT-POS` is handed the strings as written.
        if is_positional
            && matches!(index.view(), ValueView::Array(..))
            && (target.is_range()
                || matches!(target.view(), ValueView::Array(..) | ValueView::Seq(..))
                || Self::is_buf_value(&target))
        {
            index = self.positional_index_to_store(index)?;
        }
        // An array with a lazy tail reifies what the subscript reads
        // (ADR-19760); the arms below read the reified `items`.
        if is_positional {
            self.reify_array_for_index(&target, &index)?;
        }
        // A `does Sequence` class with its own `iterator` and no `AT-POS` is
        // subscripted through its elements, as `Any.AT-POS` reads `self.list`
        // (also when it composes `Positional`, which would otherwise make the
        // object its own one-element list). The List is the delegate's.
        if is_positional
            && matches!(
                target.view(),
                ValueView::Instance { .. } | ValueView::Mixin(..)
            )
            && self.is_iterator_sequence_instance(&target)
            && !self.sequence_declares_at_pos(&target)
            && let Some(Ok(list)) =
                self.try_sequence_role_delegate(&target, crate::sym!("List"), &[])
        {
            target = list;
        }
        // A role mixed into a list or a hash does not hide its elements.
        if let Some(elements) = self.types.mixed_in_elements(&target) {
            target = elements;
        }
        // `@a[1.5 but R]` reads the number, as `@a[1.5]` does.
        if is_positional
            && let ValueView::Mixin(inner, _) = index.view()
            && crate::value::types::is_built_in_number(inner)
        {
            index = inner.as_ref().clone();
        }
        // A scalar-held Range is a Range receiver for its own positional
        // indexing; only an itemized Range *index* above remains a single index.
        // A member of a `my Array enum` subscripts as its base value.
        if is_positional && let Some(base) = Self::enum_aggregate_base(&target, "AT-POS") {
            target = base;
        }
        if target.descalarize().is_range() {
            target = target.descalarize().clone();
        }
        if is_positional
            && let Some(list) = crate::vm::vm_index_capture::capture_positional_receiver(&target)
        {
            target = list;
        }
        // A `WhateverCode` subscript (`*-1`, `0..*-2`) is called with the
        // target's `.elems`, which a lazy list or an infinite Range cannot
        // report: rakudo dies with X::Cannot::Lazy before reifying anything,
        // instead of answering from whatever prefix happens to be cached.
        if is_positional
            && index_needs_target_elems(&index)
            && (crate::builtins::methods_0arg::is_lazy_count_source(&target)
                || crate::builtins::is_infinite_range(&target))
        {
            return Err(RuntimeError::cannot_lazy("elems"));
        }
        if is_positional
            && matches!(index.view(), ValueView::Whatever)
            && matches!(target.view(), ValueView::Instance { .. })
            && let Some(elements) = self.iterated_whatever_slice(&target)?
        {
            self.stack.push(elements);
            return Ok(());
        }
        // `Pkg::{*}` / `$stash{*}`: a stash is a Map of its symbols, so the
        // whatever subscript answers every symbol's value (rakudo:
        // `enum E <a b>; E::{*}` lists the enum's values, #22797).
        if !is_positional
            && matches!(index.view(), ValueView::Whatever)
            && let Some(symbols) = stash_symbols(&target)
        {
            target = symbols;
        }
        if let ValueView::Junction { kind, values } = target.view() {
            let mut results = Vec::with_capacity(values.len());
            for value in values.iter() {
                self.stack.push(value.clone());
                self.stack.push(index.clone());
                self.exec_index_op_with_positional(is_positional)?;
                results.push(self.stack.pop().unwrap_or(Value::NIL));
            }
            self.stack.push(Value::junction(kind, results));
            return Ok(());
        }
        // A Junction *key* autothreads over the subscript — EXCEPT on an object
        // hash (typed keys, §3.3), where the Junction is a genuine key object
        // (e.g. a `classify` result keyed by Junctions) looked up by encoding via
        // the normal path below. Peek through a `Scalar`/`ContainerRef` wrapper
        // (a `:=`-bound result) to find the underlying hash.
        let target_is_object_hash = {
            let mut probe = &target;
            let inner;
            if let ValueView::ContainerRef(cell) = probe.view() {
                inner = cell.load();
                probe = &inner;
            }
            match probe.descalarize().view() {
                // Only a key type that a Junction is of keeps it one key.
                ValueView::Hash(arc) => {
                    arc.has_typed_keys()
                        && (arc.key_type.is_none()
                            || super::vm_var_delete_ops::takes_junction_keys(probe))
                }
                // An `is Hash[V, K]` subclass instance keys its backing
                // storage by identity too (#20753).
                ValueView::Instance { attributes, .. } => attributes
                    .as_map()
                    .get(crate::symbol::wk::hash_storage())
                    .is_some_and(
                        |s| matches!(s.view(), ValueView::Hash(arc) if arc.has_typed_keys()),
                    ),
                _ => false,
            }
        };
        // The elements of an `is Hash[V, K]` instance are its storage's, as are
        // all of them (`$h{*}`) in any `is Hash` instance.
        if !is_positional
            && (target_is_object_hash || matches!(index.view(), ValueView::Whatever))
            && matches!(target.view(), ValueView::Instance { .. })
            && let Some(storage) = self.storage_behind_subscript(&target, false, "AT-KEY")
        {
            target = storage;
        }
        // A `Str`-keyed hash coerces a user object key through its own `.Str`
        // (#13293); an object hash keys by identity and is left alone.
        if !is_positional && !target_is_object_hash {
            index = self.hash_key_through_user_str(&target, index)?;
            index = self.hash_subclass_key(&target, index)?;
        }
        // `class H is Hash[Int, Int]`: the object hash behind the instance
        // looks a key up by its identity.
        if !is_positional
            && target_is_object_hash
            && let Some(storage) = self.inherited_hash_storage(&target)
        {
            target = storage;
        }
        // `Type[A | B]` on a type with its own `^parameterize` hands the
        // Junction to the metaclass whole: type arguments are not a dispatch
        // position, and `Kind[A | B]` is a refinement over the junction
        // (it reaches the `|args` capture of the metamethod unthreaded).
        let parameterized_by_user_metamethod = is_positional
            && index.is_junction_value()
            && match target.view() {
                ValueView::Package(name)
                    if !self.types.is_role(name.as_str())
                        && self.has_user_method(name.as_str(), "^parameterize") =>
                {
                    // The metamethod takes (type, args...): thread only when
                    // the parameter the Junction binds to would.
                    let how_args = [target.clone(), index.clone()];
                    match self.resolve_method_with_owner(
                        name.as_str(),
                        "^parameterize",
                        &how_args,
                    )? {
                        Some((_, def)) => self
                            .autothread_indices_for_method_params(&how_args, &[1], &def.param_defs)
                            .is_empty(),
                        None => false,
                    }
                }
                _ => false,
            };
        if let ValueView::Junction { kind, values } = index.view()
            && !target_is_object_hash
            && !parameterized_by_user_metamethod
        {
            let mut results = Vec::with_capacity(values.len());
            for value in values.iter() {
                self.stack.push(target.clone());
                self.stack.push(if is_positional {
                    value.clone()
                } else {
                    one_key(value)
                });
                self.dispatch.type_name_subscript = names_type;
                self.exec_index_op_with_positional(is_positional)?;
                results.push(self.stack.pop().unwrap_or(Value::NIL));
            }
            self.stack.push(Value::junction(kind, results));
            return Ok(());
        }
        // If target is a HashEntryRef, resolve it to the actual value and re-index.
        if let ValueView::HashEntryRef { .. } = target.view() {
            let resolved = target.hash_entry_read();
            // If the resolved value is a Hash, push it as the target for indexing.
            // This supports chained autovivification (e.g. %h<a><b><c>).
            self.stack.push(resolved);
            self.stack.push(index);
            return self.exec_index_op_with_positional(is_positional);
        }
        // Unwrap Scalar containers so subscript access works through itemized
        // values (e.g. `$hash.item<key>` or `from-json(…)<key>`).
        if let ValueView::Scalar(inner) = target.view() {
            self.stack.push(inner.clone());
            self.stack.push(index);
            return self.exec_index_op_with_positional(is_positional);
        }
        // Decontainerize a `:=`-bound container cell so a read through a bound
        // element (`$x<k>` where `$x<k>` resolves to a `ContainerRef`) sees the
        // shared, held container rather than the cell wrapper.
        if let ValueView::ContainerRef(cell) = target.view() {
            let inner = cell.load();
            self.stack.push(inner);
            self.stack.push(index);
            return self.exec_index_op_with_positional(is_positional);
        }
        // An enum value used as a POSITIONAL subscript numifies to its value
        // (`@a[Green]` is `@a[1]`): an enum value is a `Cool`, and the subscript
        // protocol numifies its index, exactly as the explicit `@a[+Green]` /
        // `@a[Green.Int]` spellings already did. Business::CreditCard indexes its
        // obsolete-brand table by the card type it just looked up
        // (`@renamed[$found]`), which answered `Nil` for every card.
        //
        // Gated on `is_positional` so an ASSOCIATIVE subscript keeps the enum
        // itself as the key — `%h{Green}` is keyed by the enum value, not by its
        // ordinal, and numifying it there would break the matching write.
        //
        // `as_index_i64` (not `as_i64`) so a STRING-valued enum is left alone
        // rather than folded to element 0: raku numifies it through `Str.Int`
        // and dies with X::Str::Numeric.
        //
        // Never on a type-object target: `R[More]` / `R[True]` on a role is a
        // PARAMETERIZATION, whose argument is the enum value itself (rakudo:
        // `role R[$b] { }; R[More]` binds `$b` to `Order::More`, named
        // `R[Order]`). Numifying it there bound the role parameter to `1`.
        let target_is_type_object = matches!(target.view(), ValueView::Package(_));
        // `$x[0]` of an unassigned `$x` reads an element; only a type NAME is
        // parameterized. A class with its own `AT-POS` answers below.
        if is_positional
            && !names_type
            && let ValueView::Package(name) = target.view()
            && !self.has_user_method(name.as_str(), "AT-POS")
        {
            if crate::vm::vm_lazy_index_prefix::is_unread_index(&index) {
                index = self.lazy_index_within(index, &target, false)?;
            }
            let result = self.index_type_object(&target, &index)?;
            self.stack.push(result);
            return Ok(());
        }
        if is_positional
            && !target_is_type_object
            && let ValueView::Enum { value, .. } = index.view()
            && let Some(i) = value.as_index_i64()
        {
            index = Value::int(i);
        }
        // `Bool` is `enum Bool <False True>`, so the same rule gives
        // `@a[True] == @a[1]` and `@a[False] == @a[0]`. It is a distinct
        // `ValueView`, never `ValueView::Enum`, so it needs its own arm.
        // Positional-only for the same reason: `%h{True}` is keyed by the Bool.
        if is_positional
            && !target_is_type_object
            && let ValueView::Bool(b) = index.view()
        {
            index = Value::int(i64::from(b));
        }
        // If target is a Failure, propagate it (// will catch it as undefined)
        if crate::value::failure_class::is_failure_value(&target) {
            self.stack.push(target);
            return Ok(());
        }
        // A user-declared `multi sub postcircumfix:<[ ]>`/`postcircumfix:<{ }>`
        // intercepts the bracket-subscript OPERATOR itself for a matching
        // (invocant, index) type pair — this must be consulted before the
        // built-in AT-POS/AT-KEY protocol dispatch below, mirroring how
        // `prefix:<~>`/`infix:<...>` operator overloads are checked ahead of
        // their native fallback (`vm_misc_coerce.rs`, `builtins_operators_infix.rs`).
        // See todo/deep/user-postcircumfix-index-not-dispatched-for-instances.md.
        if matches!(
            target.view(),
            ValueView::Instance { .. }
                | ValueView::Mixin(..)
                | ValueView::Array(..)
                | ValueView::Hash(_)
        ) && !core_subscript_call
            // A typed array can carry a user-defined postcircumfix overload
            // (`DataSlice @rows, Whatever`) that turns `rows[*]` into a new
            // object.  The Whatever-specific mixin path below must retain its
            // own handling, but ordinary arrays and instances (`DataFrame:D $df,
            // Whatever`) need overload resolution here.
            && (!matches!(index.view(), ValueView::Whatever)
                || matches!(target.view(), ValueView::Array(..) | ValueView::Instance { .. })
                // A punned role instance is a mixin over an `Instance`.
                || matches!(target.view(), ValueView::Mixin(inner, _)
                    if matches!(inner.view(), ValueView::Instance { .. })))
            // No user routine named so in scope (the three places below look):
            // skip the argument vectors and the resolution of every plain
            // `@a[$i]` read (#15394).
            && self.user_subscript_candidate_possible(
                crate::lexical_builtin_op::postcircumfix_of_subscript(is_positional),
                is_positional,
            )
            // A plain list that no user candidate in the table can take by
            // type (#21074).
            && !(is_positional && self.plain_list_skips_user_subscript_filled(&target))
        {
            // A typed `CArray` element read through NativeCall's imported
            // family, answered by the VM (ADR-22471 D2).
            if is_positional && let Some(elem) = self.try_carray_read_intrinsic(&target, &index) {
                self.stack.push(elem?);
                return Ok(());
            }
            let op_name = crate::lexical_builtin_op::postcircumfix_of_subscript(is_positional);
            let args = vec![target.clone(), index.clone()];
            // The candidates a block-scoped `use` imported come first; none
            // accepting the operands leaves the subscript to the built-in
            // (ADR-8751 stage 2).
            if let Some(result) = self.try_lexical_operator_candidates(op_name, args.clone()) {
                if let Some(value) = result? {
                    self.stack.push(value);
                    return Ok(());
                }
            } else if let Some(value) = self.try_exported_captured_family(op_name, args.clone())? {
                // A `sub EXPORT` hook handed the family out as `&postcircumfix:<[ ]>`:
                // its candidates are private to the exporter, so the registry
                // below never holds them (Red's JSON-column subscripts).
                self.stack.push(value);
                return Ok(());
            } else if let Some(def) = self
                .resolve_function_with_types(op_name, &args)
                .ok()
                .flatten()
                // Without a user `proto`, CORE's read candidates join the
                // family and outrank a user candidate with a capture or a
                // slurpy unless it is narrower than them (#21928).
                .filter(|def| {
                    !self.core_subscript_candidates_compete(op_name)
                        || !self.core_read_candidate_outranks(def, &index)
                })
            {
                let result = self.call_user_subscript(&def, args)?;
                self.stack.push(result);
                return Ok(());
            }
        }
        // An object used as a positional subscript is its `Int`, in a program
        // whose own `postcircumfix:<[ ]>` was asked first just above.
        if is_positional
            && matches!(
                target.view(),
                ValueView::Array(..) | ValueView::Seq(_) | ValueView::Slip(_)
            )
        {
            index = self.object_subscript(index)?;
        }
        // A key subscript of a value with no keys fails, whatever the key
        // (`vm_keyless_subscript`): it never addresses an element.
        if !is_positional && let Some(answer) = self.keyless_key_read(&target, &index) {
            self.stack.push(answer);
            return Ok(());
        }
        // Past any user `postcircumfix:<[ ]>` (which sees the raw index), a
        // single non-integer real subscript addresses the element its `Int`
        // names, whatever the target (`$range[6.0]`; Rakudo's CORE
        // `postcircumfix:<[ ]>` calls `AT-POS(pos.Int)`).
        // A type object's `[ ]` is parameterization (`R[True]`, `Array[Int]`),
        // whose arguments bind as given.
        if is_positional && !matches!(target.view(), ValueView::Package(_)) {
            index = crate::vm::vm_positional_index_key::positional_index_as_int(index);
        }
        if crate::vm::vm_lazy_index_prefix::is_unread_index(&index) {
            index = if is_positional {
                self.lazy_index_to_read(index, &target)?
            } else {
                self.lazy_index_within(index, &target, true)?
            };
        }
        // A not-yet-read `IO::Handle.lines`/`.words` Seq (ADR-0034's
        // `SeqSource::IoLines`, formerly the separate `LazyIoLines`) must be
        // reified before indexing can read its elements. When the subscript's
        // needed count can be determined statically (an Int/Range/slice-of-
        // those), reify only that bounded prefix — `words($fh, :close)[1,
        // 2]` must leave the handle open (`:close` only auto-closes on a read
        // that actually hits EOF), which a full reify would defeat. Every
        // other shape (a subscript this helper can't bound) falls back to
        // reifying the whole source, same as any other consumer.
        // A `Str.comb` / `.lines` / `.words` Seq takes the same bounded path:
        // `$str.comb[0]` cuts one grapheme, not the whole string.
        let mut prefix_pulled = false;
        if let ValueView::Seq(body) = target.view()
            && body.needs_touch()
        {
            let body = std::sync::Arc::clone(&body);
            match seq_subscript_needed_count(&index) {
                Some(needed) => {
                    self.reify_seq_body_prefix(&body, needed)?;
                    prefix_pulled = true;
                }
                None => {
                    self.pull_seq_body(&body)?;
                }
            }
            // `body` is shared by `target` (both alias the same
            // `Arc<SeqBody>`); the reify above already filled it in place.
        }
        // An unbounded range the integer-range arms below cannot index by
        // arithmetic (`1.5..*`, `"a"..*`, `^Inf`) is indexed as its
        // `unbounded_range::lazy_list`, which reifies only as far as the
        // largest index asked for, whatever the element type.
        if is_positional
            && target.is_range()
            && range_params(&target).is_none()
            && let Some(ll) = crate::runtime::unbounded_range::lazy_list(&target)
        {
            target = Value::lazy_list(crate::gc::Gc::new(ll));
        }
        // `@lazy[2..*]` over an infinite list is the rest of that list, still
        // lazy (Rakudo): a `.skip` stage, instead of forcing an endless prefix.
        if is_positional
            && let ValueView::LazyList(ll) = target.view()
            && ll.is_genuinely_lazy()
            && !ends_when_read(&ll)
            && let Some(ValueView::Int(skip)) = crate::runtime::unbounded_range::first(&index)
                .as_ref()
                .map(Value::view)
            && skip >= 0
            && let Some(rest) = self.lazy_stream(&target, "skip", &[Value::int(skip)])?
        {
            self.stack.push(rest);
            return Ok(());
        }
        if let ValueView::LazyList(ll) = target.view() {
            ll.keep_elements()?;
            let forced = self.force_lazy_list_for_index(&ll, &index)?;
            target = Value::array_with_kind(
                crate::value::Value::array_arc(forced),
                crate::value::ArrayKind::List,
            );
        }
        // Normalize ordinary Seq/Slip targets to List for uniform handling.
        // A mutable collection producer's Seq is different: its elements are
        // the source's live Scalar cells, and the Seq arms below must return
        // those cells without passing through `resolve_array_entry`.
        if let ValueView::Seq(items) = target.view() {
            // Subscript on a consumed Seq throws X::Seq::Consumed.
            // Subscript on any Seq marks it as cached (can be used again).
            if items.is_consumed() {
                return Err(crate::value::seq_consumed_error());
            }
            items.mark_cache_requested();
            // A single non-negative position reads its element in place:
            // normalizing to a List below copies the whole Seq, which made
            // `$seq[$_] for ^$n` quadratic (#13023). It answers what the
            // List's `resolve_array_entry` would: a bound cell's value, and
            // `Nil` past the end.
            if is_positional
                && !items.has_element_containers()
                && let ValueView::Int(i) = index.view()
                && i >= 0
            {
                let elems: &[Value] = if prefix_pulled {
                    items.live_generation()
                } else {
                    &items
                };
                let elem = match elems.get(i as usize) {
                    Some(v) if v.is_container_ref() => v.deref_container(),
                    Some(v) if v.is_hash_entry_ref_value() => v.hash_entry_read(),
                    Some(v) => v.clone(),
                    None => Value::NIL,
                };
                self.stack.push(elem);
                return Ok(());
            }
            if !items.has_element_containers() {
                // After a bounded prefix pull, read just the pulled prefix:
                // going through `Deref` would cut the rest of a `Str` cursor
                // (`SeqBody::settle_pure_source`), undoing the bound.
                let elems = if prefix_pulled {
                    items.live_generation().to_vec()
                } else {
                    items.to_vec()
                };
                target = Value::array_with_kind(
                    crate::value::Value::array_arc(elems),
                    crate::value::ArrayKind::List,
                );
            }
        } else if let ValueView::Slip(items) = target.view() {
            target = Value::array_with_kind(
                crate::value::Value::array_arc(items.to_vec()),
                crate::value::ArrayKind::List,
            );
        }
        // Normalize index: convert Seq/LazyList indices to Array for
        // uniform handling in the match below.
        let is_lazy_index = matches!(index.view(), ValueView::LazyList(..));
        let index = if let ValueView::LazyList(ll) = index.view() {
            let within = match target.view() {
                ValueView::Array(items, _) => self.lazy_index_prefix_within(&ll, items.len()),
                // An `is Array` subclass instance reads the same way: its
                // elements are its backing storage's (`$a[1, 3 ... *]`).
                ValueView::Instance { attributes, .. } => attributes
                    .as_map()
                    .get(crate::symbol::wk::array_storage())
                    .and_then(|storage| match storage.view() {
                        ValueView::Array(items, _) => Some(items.len()),
                        _ => None,
                    })
                    .and_then(|len| self.lazy_index_prefix_within(&ll, len))
                    // The prefix ends with the first index past the end, which
                    // the Array slice loop stops at and an instance's per-index
                    // read would answer `Any` for.
                    .map(|prefix| {
                        prefix.map(|mut indices| {
                            indices.pop();
                            indices
                        })
                    }),
                _ => None,
            };
            let items = match within {
                Some(items) => items?,
                None => self.force_lazy_list_vm(&ll)?,
            };
            Value::array(items)
        } else if let ValueView::Seq(items) = index.view() {
            Value::array_with_kind(
                crate::value::Value::array_arc(items.to_vec()),
                crate::value::ArrayKind::List,
            )
        } else if let ValueView::Slip(items) = index.view() {
            // A capture/slip index (`%h{|@keys}`) is a multi-key slice. Keep
            // its flattened elements as a List so the Hash slice arm can read
            // each key in order instead of treating the Slip as one scalar
            // key and falling through to the missing-key default.
            Value::array_with_kind(
                crate::value::Value::array_arc(items.to_vec()),
                crate::value::ArrayKind::List,
            )
        } else {
            index
        };
        // The keys a lazy or deferred list yielded just now. A type takes its
        // arguments as they are (`R[$x, Str]`).
        let index = if is_positional
            && !matches!(
                target.view(),
                ValueView::Package(_) | ValueView::ParametricRole { .. }
            ) {
            self.undefined_indices_as_int(index)?
        } else if !matches!(index.view(), ValueView::Array(..)) {
            index
        } else {
            self.hash_key_through_user_str(&target, index)?
        };
        // Itemized arrays ($[...]) used as indices should be numified (for
        // positional access) or stringified (for associative access) rather
        // than treated as slices. A role's `[...]` is parameterisation, not
        // subscripting: `R[$v]` passes the array itself as one argument.
        let parameterises_role = matches!(target.view(), ValueView::Package(name)
            if self.types.is_role(name.as_str()));
        let index = if let ValueView::Array(items, kind) = index.view()
            && kind.is_itemized()
            && !parameterises_role
        {
            if is_positional {
                // Numify: elems count
                Value::int(items.len() as i64)
            } else {
                // Stringify: space-separated
                let parts: Vec<String> = items.iter().map(|v| v.to_str_context()).collect();
                Value::str(parts.join(" "))
            }
        } else {
            index
        };
        // Object hash shortcut: when the target hash has a key_type constraint,
        // use .WHICH-based lookup and enforce key type checking on access.
        // A Range used as an ASSOCIATIVE hash subscript is a multi-key slice:
        // `%h{"b".."c"}` selects the keys "b","c". (For arrays a Range is a
        // positional slice and is handled elsewhere, so only expand it for Hash
        // targets here.) A `[...]` Range is positional even on a hash — the hash
        // is a one-element list there — so it is left for the arm that knows to
        // throw on an out-of-range start without reifying a lazy range.
        let mut index =
            if !is_positional && matches!(target.view(), ValueView::Hash(_)) && index.is_range() {
                Value::array(crate::runtime::utils::value_to_list(&index))
            } else {
                index
            };
        // A `[...]` subscript numifies its index — `AT-POS` takes an `Int` — so a
        // string index is a NUMBER and never a key: `@a["1"]` is `@a[1]`, `"1.9"`
        // truncates to 1, and a string that does not numify is an X::Str::Numeric
        // Failure. This is what stops an Associative from reading `$h["a"]` as
        // the key `a`; the `{...}` spelling, which does ask for a key, is
        // untouched because it does not set `is_positional`.
        //
        // A `Package` target is excluded because `[...]` on a type name is not a
        // subscript at all but a PARAMETERIZATION (`role Doc[Str $d]` invoked as
        // `Doc[$doc]` compiles to this same op), and `Instance`/`Mixin` are left
        // to their own subscript protocol.
        // A class with its own `AT-POS` is subscripted through CORE's
        // `postcircumfix:<[ ]>`, which calls `AT-POS(pos.Int)`: a numeric
        // string reaches it as its `Int`, any other as the coercion's Failure
        // (#21966).
        let user_at_pos = is_positional
            && matches!(index.view(), ValueView::Str(_))
            && match target.view() {
                ValueView::Instance { .. } | ValueView::Mixin(..) => {
                    self.sequence_declares_at_pos(&target)
                }
                _ => false,
            };
        if is_positional
            && (user_at_pos
                || match target.view() {
                    ValueView::Package(..) | ValueView::Mixin(..) => false,
                    // An instance of an `is Array` subclass is a positional
                    // container: its `AT-POS` takes an `Int`.
                    ValueView::Instance { class_name, .. } => {
                        self.class_inherits_array(class_name.as_str())
                    }
                    _ => true,
                })
            && let ValueView::Str(s) = index.view()
        {
            match crate::runtime::str_numeric::parse_raku_str_to_numeric(&s) {
                Some(n) => index = Value::int(numeric_index_to_int(&n)),
                None if user_at_pos => {
                    let failure = crate::builtins::methods_0arg::str_numeric_failure(&s);
                    let value =
                        self.try_compiled_method_or_interpret(target, "AT-POS", vec![failure])?;
                    self.stack.push(value);
                    return Ok(());
                }
                None => {
                    // raku hands the coercion Failure on to `AT-POS`, where it
                    // surfaces as the read's result.
                    self.stack
                        .push(crate::builtins::methods_0arg::str_numeric_failure(&s));
                    return Ok(());
                }
            }
        }
        if let ValueView::Hash(items) = target.view() {
            let hash_val = Value::hash_with_data(items.clone());
            // A shaped hash (#19283) takes `%h<a>` / `%h{$keys}` as a key list,
            // possibly a prefix of one.
            if crate::value::shaped_hash::shaped_hash_dims(&hash_val).is_some()
                && !matches!(
                    index.view(),
                    ValueView::Whatever | ValueView::Nil | ValueView::Sub(..)
                )
            {
                let parts = crate::runtime::methods_shaped_hash::shaped_hash_parts(&index);
                if let Some(value) = self.shaped_hash_read(&hash_val, &parts)? {
                    self.stack.push(value);
                    return Ok(());
                }
            }
            // `%h[0]` asks for no key: the hash is a list of one there.
            if !is_positional
                && let Some(key_type) = self.hash_key_type(&hash_val)
                && !matches!(index.view(), ValueView::Whatever)
            {
                let index = self.coerced_hash_index(&hash_val, index)?;
                // `Any`/`Mu` key types accept every object (including a Junction
                // key, which `type_matches_value` would otherwise autothread and
                // reject). Skip the per-key check for them.
                let key_unconstrained = matches!(key_type.as_str(), "Any" | "Mu");
                if let ValueView::Array(keys, ..) = index.view() {
                    for k in keys.iter() {
                        if !key_unconstrained && !self.declared_type_matches(&key_type, k) {
                            return Err(
                                self.typecheck_binding_parameter_failure("key", &key_type, k)
                            );
                        }
                    }
                    let default = self.typed_container_default(&hash_val);
                    let result = Value::array(
                        keys.iter()
                            .map(|k| {
                                let key = k.deref_container();
                                let which = crate::runtime::utils::value_which_key(&key);
                                let v = self.resolve_hash_entry(&items, &which);
                                let v = if v.is_nil() {
                                    let encoded = Value::hash_key_encode(&key);
                                    self.resolve_hash_entry(&items, &encoded)
                                } else {
                                    v
                                };
                                if v.is_nil() { default.clone() } else { v }
                            })
                            .collect(),
                    );
                    self.stack.push(result);
                    return Ok(());
                }
                if !key_unconstrained && !self.declared_type_matches(&key_type, &index) {
                    return Err(self.typecheck_binding_parameter_failure("key", &key_type, &index));
                }
                let which = self.which_key(&index);
                let v = self.resolve_hash_entry(&items, &which);
                // Fall back to hash_key_encode format (for hashes built from lists)
                let v = if v.is_nil() {
                    let encoded = Value::hash_key_encode(&index);
                    self.resolve_hash_entry(&items, &encoded)
                } else {
                    v
                };
                let result = if v.is_nil() {
                    self.typed_container_default(&hash_val)
                } else {
                    v
                };
                self.stack.push(result);
                return Ok(());
            }
        }
        // The key of a parameterized QuantHash (`Set[Int]`, `SetHash[Date()]`) is
        // checked or coerced before the lookup.
        let mut index = self.quanthash_subscript(&target, index)?;
        // A user-defined `method ^parameterize` on the type's metaclass owns
        // `Type[...]`: Rakudo's `type_object[args]` is exactly a call to the
        // HOW's `parameterize`, and declaring one is the documented way to make
        // an otherwise non-parametric class/grammar parametric
        // (`Language/mop.rakudoc`'s "parametric" archetype example, which
        // mixes roles into a grammar). Without this the declaration was
        // ignored and the subscript fell through to X::NotParametric below.
        // Roles are left to the currying arm inside the match: their
        // parameterization is the built-in role-currying protocol, not a
        // metaclass method.
        if is_positional
            && let ValueView::Package(name) = target.view()
            && !self.types.is_role(name.as_str())
            && self.has_user_method(name.as_str(), "^parameterize")
        {
            // Only a comma list spreads into several type arguments
            // (`T[Int, Str]`); an itemized array is ONE argument.
            let type_args = match index.view() {
                ValueView::Array(items, crate::value::ArrayKind::List) => items.to_vec(),
                _ => vec![index.clone()],
            };
            let result = self.parameterize_by_user_metamethod(target.clone(), type_args)?;
            self.stack.push(result);
            return Ok(());
        }
        // A user-defined `AT-POS` on a type object owns positional indexing of
        // that object. This is distinct from `Type[...]` parameterization:
        // `C.[29]` dispatches to `C.AT-POS(29)` even when C is otherwise a
        // non-parametric class. Keep this after `^parameterize`, whose method
        // is the metaclass hook for genuine type-argument syntax.
        if is_positional
            && let ValueView::Package(name) = target.view()
            && self.has_user_method(name.as_str(), "AT-POS")
        {
            let result = self.try_compiled_method_or_interpret(
                target.clone(),
                "AT-POS",
                vec![index.clone()],
            )?;
            self.stack.push(result);
            return Ok(());
        }
        if !is_positional
            && let ValueView::Package(name) = target.view()
            && self.has_user_method(name.as_str(), "AT-KEY")
        {
            let result = self.try_compiled_method_or_interpret(
                target.clone(),
                "AT-KEY",
                vec![index.clone()],
            )?;
            self.stack.push(result);
            return Ok(());
        }
        // Cost: O(1) per associative key read, excluding the user method body.
        // Braces select AT-KEY even when their key is numeric or a Regex (a
        // `Regex:D` AT-KEY candidate is how Map::Match answers `$m{/^wh/}`). In particular,
        // the inherited Any.AT-POS must not intercept an integer key, and a
        // fractional key must reach AT-KEY without positional truncation.
        if !is_positional && let Some(result) = self.object_key_subscript(&target, &index)? {
            self.stack.push(result);
            return Ok(());
        }
        if is_positional && matches!(target.view(), ValueView::Array(..)) {
            crate::vm::vm_var_multidim_helpers::reject_pair_positional_index(&index)?;
            if !matches!(index.view(), ValueView::Whatever | ValueView::HyperWhatever)
                && let Some(mut within) =
                    self.shaped_subscript(&target, std::slice::from_ref(&index))?
            {
                index = within.pop().unwrap_or(index);
            }
        }
        if !is_positional && let Some(result) = self.pair_key_slice(&target, &index) {
            self.stack.push(result);
            return Ok(());
        }
        if is_positional && let Some(result) = self.one_item_computed_subscript(&target, &index)? {
            self.stack.push(result);
            return Ok(());
        }
        // ADR-0068 §20: the Array arms below walk the target's node, which
        // another thread may be restructuring. They run no user code, so they
        // hold the node's stripe -- except a `WhateverCode` index (`@a[*-1]`,
        // `@a[0, *-2]`), whose closure runs in the arm: that reads a snapshot.
        // A string-keyed Hash's arms run no user code either and read a table
        // another thread can rehash or refill in place (#18651); an object
        // hash keys through `.WHICH`, which can be user code, so it is not
        // held across that.
        let _read = if crate::value::container_lock::multi_mutator_threads_live()
            && matches!(target.view(), ValueView::Array(..) | ValueView::Hash(..))
        {
            if index_needs_target_elems(&index) {
                if let Some(copy) = crate::value::container_read::shared_snapshot(&target) {
                    target = copy;
                }
                None
            } else {
                let guard = ContainerStructGuard::acquire_for(None, &target);
                // The key-type test reads the node too, so it runs under the
                // stripe (#18667); an object hash then lets it go before its
                // `.WHICH` keying can run user code.
                match target.view() {
                    ValueView::Hash(items)
                        if items.key_type.is_some() || items.has_typed_keys() =>
                    {
                        drop(guard);
                        None
                    }
                    _ => guard,
                }
            }
        } else {
            None
        };
        let result = match (target.view(), index.view()) {
            // Any subscript (positional or associative) on Nil yields Nil again,
            // so chained access such as `Nil[0][2]` or `Nil<a><b>` keeps
            // returning Nil rather than an out-of-range Failure.
            // A slice of it reads Nil for each index, and it has no keys.
            (ValueView::Nil, ValueView::Array(items, kind)) if !kind.is_itemized() => {
                Value::array(vec![Value::NIL; items.len()])
            }
            (ValueView::Nil, ValueView::Whatever) if is_positional => {
                Value::array(vec![Value::NIL])
            }
            (ValueView::Nil, ValueView::Whatever) => Value::array(Vec::new()),
            (ValueView::Nil, _)
                if index.is_range()
                    && !crate::runtime::utils::subscript_range_end_unbounded(&index) =>
            {
                let indices = crate::runtime::utils::value_to_list(&index);
                Value::array(vec![Value::NIL; indices.len()])
            }
            (ValueView::Nil, _) => Value::NIL,
            // A `[...]` read of a value that does not do `Positional` sees it as
            // a ONE-ELEMENT list holding itself (raku's `Any.AT-POS`): index 0 is
            // the value, and every other index is an out-of-range Failure. This
            // has to precede the Hash/Set/Bag/Mix arms below, which answer the
            // *associative* question — `$s[0]` is the Set itself, while `$s{0}`
            // stays the membership of the key `0`.
            //
            // A `*` subscript is a different question — every index of the
            // value's own `.list`, which for an Associative is its pairs
            // (`{a => 1}[*]` is `(:a(1),)`, not the hash) — so it gets its own
            // arm rather than the one-element rule.
            (_, ValueView::Whatever)
                if is_positional
                    && (!target.is_mixin_value() || target.is_one_element_scalar())
                    && target.is_one_element_under_positional_subscript() =>
            {
                // Decontainerized first, so a hash held in a `$` still lists its
                // pairs rather than counting as the single item its itemization
                // makes it in list context.
                let listed = target.clone().with_hash_itemized(false);
                Value::array(crate::runtime::utils::value_to_list(&listed))
            }
            (_, ValueView::Int(_) | ValueView::Num(_) | ValueView::Array(..))
                if is_positional
                    && target.is_one_element_under_positional_subscript()
                    && !matches!(
                        index.view(),
                        ValueView::Array(_, crate::value::ArrayKind::ItemList)
                    ) =>
            {
                one_element_positional_read(&target, &index)
            }
            // A RANGE slice of the same one-element list. Unlike the single-index
            // read, which answers a Failure, a range that names a place other
            // than 0 THROWS eagerly — `'foo'[2..3]` is X::OutOfRange with
            // `got => 2` (roast S02-types/lists.t) — and it must not reify a
            // lazy range (`'foo'[2..*]`) to discover that.
            (_, _)
                if is_positional
                    && target.is_one_element_under_positional_subscript()
                    && index.is_range() =>
            {
                if one_element_range_is_empty(&index)? {
                    Value::array(Vec::new())
                } else {
                    Value::array(vec![one_element_positional_read(&target, &Value::int(0))])
                }
            }
            // Whatever (*) index on Array: @a[*] returns all elements as a List
            (ValueView::Array(items, _), ValueView::Whatever) => {
                Self::whatever_slice(&target, &items)
            }
            (_, ValueView::Whatever) if target.is_range() => {
                if crate::builtins::is_infinite_range(&target) {
                    return Err(RuntimeError::cannot_lazy("elems"));
                }
                Value::array(crate::runtime::utils::value_to_list(&target))
            }
            // HyperWhatever (**) hammer index on Array: @a[**] recursively
            // descends through nested arrays and returns every leaf element as a
            // flat List (e.g. `[0,[1,[2,3]]][**]` == `(0,1,2,3)`).
            (ValueView::Array(items, _is_arr), ValueView::HyperWhatever) => {
                let mut leaves = Vec::new();
                hyperwhatever_hammer_collect(items.items(), &mut leaves);
                Value::seq(leaves)
            }
            (ValueView::Array(items, is_arr), ValueView::Int(i)) => {
                if i < 0 {
                    // Return a Failure wrapping X::OutOfRange — `//` treats it as
                    // undefined but any further use (e.g. subscripting) will throw.
                    let mut attrs = std::collections::HashMap::new();
                    attrs.insert("what".to_string(), Value::str_from("Index"));
                    attrs.insert("got".to_string(), Value::int(i));
                    attrs.insert("range".to_string(), Value::str_from("0..^Inf"));
                    attrs.insert(
                        "message".to_string(),
                        Value::str(format!(
                            "Index out of range. Is: {}, should be in 0..^Inf",
                            i
                        )),
                    );
                    let ex = Value::make_instance(crate::sym!("X::OutOfRange"), attrs);
                    let mut failure_attrs = std::collections::HashMap::new();
                    failure_attrs.insert("exception".to_string(), ex);
                    crate::value::failure_class::new_failure(failure_attrs)
                } else if is_arr.is_shaped() && (i as usize) >= items.len() {
                    // Shaped arrays have fixed size; accessing beyond bounds dies
                    return Err(RuntimeError::new(format!(
                        "Index {} for dimension 1 out of range (must be 0..{})",
                        i,
                        items.len().saturating_sub(1)
                    )));
                } else {
                    let default = self
                        .typed_container_default(&Value::array_with_kind(items.clone(), is_arr));
                    self.resolve_array_entry(&items, is_arr, i as usize, default)
                }
            }
            (ValueView::Array(..), ValueView::Array(indices, ..)) => {
                // Positional slice: @a[0,1,2] returns (@a[0], @a[1], @a[2]).
                // An array-valued subscript is ALWAYS a slice, so a single
                // element (`@a[@b]`, `@a[(1,)]`) still yields a 1-list, not a
                // scalar (raku: `@a[(1,)]` is `(20,)`, not `20`).
                let ValueView::Array(items, kind) = target.view() else {
                    unreachable!()
                };
                let mut out = Vec::with_capacity(indices.len());
                let len = items.len() as i64;
                for idx in indices.iter() {
                    // A range that comes in its variable's container; one in a
                    // `$` is one index, its number of elements.
                    let held_range = held_range_index(idx)?;
                    let idx = held_range.as_ref().unwrap_or(idx);
                    // Resolve WhateverCode indices (e.g. *-1, *-3)
                    let resolved_idx = self.eval_whatever_code_index(idx, len);
                    let effective_idx = resolved_idx.as_ref().unwrap_or(idx);
                    // Nested list index: @a[0,(1,2)] => (a[0], (a[1], a[2]))
                    // A `LazyList` sublist (`@a[1,(lazy 3,4,5)]`) recurses too,
                    // so the nested slice gets the lazy stop-at-boundary
                    // semantics via the top-level `is_lazy_index` normalization.
                    if matches!(
                        effective_idx.view(),
                        ValueView::Array(..)
                            | ValueView::Seq(..)
                            | ValueView::Slip(..)
                            | ValueView::LazyList(..)
                            // `@a[(*, 1)]`: all elements, as one list.
                            | ValueView::Whatever
                    ) {
                        self.stack.push(target.clone());
                        self.stack.push(effective_idx.clone());
                        self.exec_index_op_with_positional(is_positional)?;
                        let part = self.stack.pop().unwrap_or(Value::NIL);
                        // A part that names nothing leaves nothing.
                        if !names_no_element(&part) {
                            out.push(part);
                        }
                    // Range index in a multi-index context produces a sublist
                    } else if let Some(range_items) =
                        resolve_range_index_slice(effective_idx, &items, kind, len, self)
                    {
                        if !range_items.is_empty() {
                            out.push(Value::array(range_items));
                        }
                    } else if let Some(i) = slice_position(effective_idx).filter(|i| *i < 0) {
                        return Err(position_error(i));
                    } else if let Some(i) =
                        crate::vm::vm_var_multidim_helpers::index_to_usize(effective_idx)
                    {
                        if is_lazy_index && i >= items.len() {
                            // Lazy index: stop at array boundary
                            break;
                        }
                        let def = self.typed_container_default(&target);
                        out.push(self.slice_array_entry(&items, kind, i, def));
                    } else if !is_lazy_index {
                        out.push(self.typed_container_default(&target));
                    }
                }
                self.slice_result_value(&target, out)
            }
            // `a ^.. b` addresses the same window as `a+1 .. b`, and `a ^..^ b`
            // the same as `a+1 ..^ b`: `range_params` folds the excluded start
            // in (`@a[25^..^75]` returned Nil, Cro::WebSocket's message test).
            (
                ValueView::Array(items, kind),
                ValueView::Range(..) | ValueView::RangeExclStart(..),
            ) => {
                let (a, b) = range_params(&index).map_or((0, -1), |(a, b, ..)| (a, b));
                let source = Value::array_with_kind(items.clone(), kind);
                match inclusive_range_window(a, b, items.len())? {
                    Some((start, end_excl)) => {
                        let default = self.typed_container_default(&source);
                        let mut slice = Vec::new();
                        for i in start..end_excl {
                            slice.push(self.slice_array_entry(&items, kind, i, default.clone()));
                        }
                        self.slice_result_value(&source, slice)
                    }
                    None => self.slice_result_value(&source, Vec::new()),
                }
            }
            (
                ValueView::Array(items, kind),
                ValueView::RangeExcl(..) | ValueView::RangeExclBoth(..),
            ) => {
                let (a, b) = range_params(&index).map_or((0, 0), |(a, b, ..)| (a, b));
                let start = a.max(0) as usize;
                let end_excl = if crate::vm::vm_var_ops::range_end_is_unbounded(b) {
                    items.len()
                } else {
                    b.max(0) as usize
                };
                let source = Value::array_with_kind(items.clone(), kind);
                if start >= end_excl {
                    self.slice_result_value(&source, Vec::new())
                } else {
                    let default = self.typed_container_default(&source);
                    let mut slice = Vec::with_capacity(end_excl - start);
                    for i in start..end_excl {
                        slice.push(self.slice_array_entry(&items, kind, i, default.clone()));
                    }
                    self.slice_result_value(&source, slice)
                }
            }
            (ValueView::Array(items, is_arr), ValueView::Num(n)) => {
                let default =
                    self.typed_container_default(&Value::array_with_kind(items.clone(), is_arr));
                if n < 0.0 {
                    default
                } else {
                    self.resolve_array_entry(&items, is_arr, n as usize, default)
                }
            }
            (ValueView::Array(items, is_arr), ValueView::Rat(n, d)) if d != 0 => {
                let default =
                    self.typed_container_default(&Value::array_with_kind(items.clone(), is_arr));
                let i = (crate::value::rat_to_f64(n, d)) as usize;
                self.resolve_array_entry(&items, is_arr, i, default)
            }
            (ValueView::Array(items, is_arr), ValueView::FatRat(n, d)) if d != 0 => {
                let default =
                    self.typed_container_default(&Value::array_with_kind(items.clone(), is_arr));
                let i = (crate::value::rat_to_f64(n, d)) as usize;
                self.resolve_array_entry(&items, is_arr, i, default)
            }
            (ValueView::Array(items, is_arr), ValueView::BigRat(_, d)) if !d.is_zero() => {
                let default =
                    self.typed_container_default(&Value::array_with_kind(items.clone(), is_arr));
                let idx = runtime::to_float_value(&index).unwrap_or(0.0);
                if idx < 0.0 {
                    default
                } else {
                    self.resolve_array_entry(&items, is_arr, idx as usize, default)
                }
            }
            (ValueView::Seq(items), ValueView::Int(i)) => {
                if i < 0 {
                    Value::NIL
                } else {
                    // The prefix pulled for this subscript answers it; the
                    // rest of a live view stays unread.
                    items
                        .live_generation()
                        .get(i as usize)
                        .or_else(|| items.get(i as usize))
                        .cloned()
                        .unwrap_or(Value::NIL)
                }
            }
            // A list slice of a Seq that kept its source's element cells
            // (`[5, 6, 7].Seq[0, 2]`): the elements at those positions, as a
            // List, `Nil` past the end.
            (ValueView::Seq(items), ValueView::Array(positions, ..)) => {
                // A position in a container, a fraction, a nested list or a
                // Callable names its element as it does in a List.
                if !positions
                    .iter()
                    .all(|p| matches!(p.view(), ValueView::Int(_)))
                {
                    self.stack.push(Value::array(items.to_vec()));
                    self.stack.push(index.clone());
                    return self.exec_index_op_with_positional(is_positional);
                }
                let mut out = Vec::with_capacity(positions.len());
                for position in positions.iter() {
                    let element = match position.view() {
                        ValueView::Int(i) if i < 0 => return Err(position_error(i)),
                        ValueView::Int(i) => match items.get(i as usize) {
                            Some(v) if v.is_container_ref() => v.deref_container(),
                            Some(v) if v.is_hash_entry_ref_value() => v.hash_entry_read(),
                            Some(v) => v.clone(),
                            None => Value::NIL,
                        },
                        _ => Value::NIL,
                    };
                    out.push(element);
                }
                Value::array(out)
            }
            (ValueView::Seq(items), ValueView::Range(a, b)) => {
                let slice = match inclusive_range_window(a, b, items.len())? {
                    Some((start, end_excl)) if start < items.len() => {
                        items[start..end_excl.min(items.len())].to_vec()
                    }
                    _ => Vec::new(),
                };
                Value::seq(slice)
            }
            (ValueView::Seq(items), ValueView::RangeExcl(a, b)) => {
                let start = a.max(0) as usize;
                let end_excl = b.max(0) as usize;
                let slice = if start >= items.len() {
                    Vec::new()
                } else {
                    let end_excl = end_excl.min(items.len());
                    if start >= end_excl {
                        Vec::new()
                    } else {
                        items[start..end_excl].to_vec()
                    }
                };
                Value::seq(slice)
            }
            // `*` on a Seq that kept its source's element cells (`%h.values`,
            // which the Seq normalization above leaves as a Seq): every
            // element, as a List -- `%h.values[*]` was `Nil`
            // (Data::TypeSystem's `has-homogeneous-type`).
            (ValueView::Seq(items), ValueView::Whatever) => Value::array(items.to_vec()),
            // WhateverCode index on Seq: (1,2,3).Seq[*-1]
            (ValueView::Seq(items), ValueView::Sub(data)) => {
                let len = items.len() as i64;
                let idx = self.call_subscript_code_checked(&data, len)?;
                crate::vm::vm_var_ops::throw_if_failure(&idx)?;
                if idx.is_range() || idx.as_list_items().is_some() {
                    check_computed_positions(&idx)?;
                    self.stack.push(Value::array(items.to_vec()));
                    self.stack.push(idx);
                    return self.exec_index_op_with_positional(is_positional);
                }
                let i = match idx.view() {
                    ValueView::Int(i) => Some(i),
                    ValueView::Num(n) => Some(n as i64),
                    _ => None,
                };
                match i {
                    Some(i) if i >= 0 => items.get(i as usize).cloned().unwrap_or(Value::NIL),
                    Some(i) if i < 0 => make_out_of_range_failure(i),
                    _ => Value::NIL,
                }
            }
            // Positional indexing on Hash: Hash is not Positional, so treat as
            // single-item list. $hash[0] returns the hash itself, $hash[n>0] returns Nil.
            (ValueView::Hash(_), ValueView::Int(i)) if is_positional => {
                if i == 0 {
                    target.clone()
                } else {
                    Value::NIL
                }
            }
            (ValueView::Hash(_), ValueView::Num(n)) if is_positional => {
                if n == 0.0 {
                    target.clone()
                } else {
                    Value::NIL
                }
            }
            // A zen read walks every entry; another thread sharing the hash
            // can rehash it meanwhile, so hold its stripe (ADR-0068, #13079).
            (ValueView::Hash(items), ValueView::Whatever) => {
                let _read = ContainerStructGuard::acquire_for(None, &target);
                Value::array(items.values().cloned().collect())
            }
            (ValueView::Hash(items), ValueView::Num(f)) if f.is_infinite() && f > 0.0 => {
                let _read = ContainerStructGuard::acquire_for(None, &target);
                Value::array(items.values().cloned().collect())
            }
            (ValueView::Hash(items), ValueView::Array(keys, ..)) => {
                let source = Value::hash_with_data(items.clone());
                // A symbol a pseudo-stash lacks is `Nil`, in a slice as alone.
                let default = if items.declared_type.as_deref() == Some("PseudoStash") {
                    Value::NIL
                } else {
                    self.typed_container_default(&source)
                };
                Value::array(
                    keys.iter()
                        .map(|k| {
                            let key = k.to_string_value();
                            // An associative SLICE hands out the hash's own
                            // element containers, the same way `%h.values` does:
                            // `for %h<a b> { $_ = 5 }` writes through. Declines
                            // for a `Map` and for an absent key, where the
                            // ordinary read below answers the typed default.
                            if let Some(cell) =
                                crate::vm::vm_element_producers::hash_element_cell_at(&source, &key)
                            {
                                return cell;
                            }
                            let v = self.resolve_hash_entry(&items, &key);
                            if v.is_nil() && !holds_bare_nil(&items, &key) {
                                default.clone()
                            } else {
                                v
                            }
                        })
                        .collect(),
                )
            }
            (ValueView::Hash(items), ValueView::Str(key)) => {
                let v = self.resolve_hash_entry(&items, &key);
                if v.is_nil() && !holds_bare_nil(&items, &key) {
                    if items.declared_type.as_deref() == Some("PseudoStash") {
                        // A symbol absent from `MY::`/`CALLER::` reads as `Nil`
                        // (not the Any type object of an ordinary hash miss),
                        // and as an `X::NoSuchSymbol` Failure from a 6.e stash.
                        if items.pseudo_stash_6e && !items.contains_key(key.as_str()) {
                            Self::no_such_symbol_failure(&format!("MY::<{}>", key.as_str()))
                        } else {
                            Value::NIL
                        }
                    } else {
                        self.typed_container_default(&Value::hash_with_data(items.clone()))
                    }
                } else {
                    v
                }
            }
            (ValueView::Hash(items), ValueView::Int(key)) => {
                let key_str = key.to_string();
                let v = self.resolve_hash_entry(&items, &key_str);
                if v.is_nil() && !holds_bare_nil(&items, &key_str) {
                    self.typed_container_default(&Value::hash_with_data(items.clone()))
                } else {
                    v
                }
            }
            (ValueView::Hash(items), _) => {
                // A bare type object used as a plain-hash key coerces to the
                // empty string with Rakudo's "uninitialized value of type X in
                // string context" warning (a user `.Str`/`.Stringy` dispatches
                // instead). Object hashes never reach here — they key by WHICH.
                let key_str = if Self::key_runs_str(&index) {
                    self.plain_hash_key(&index)?
                } else {
                    index.to_string_value()
                };
                let v = self.resolve_hash_entry(&items, &key_str);
                if v.is_nil() && !holds_bare_nil(&items, &key_str) {
                    self.typed_container_default(&Value::hash_with_data(items.clone()))
                } else {
                    v
                }
            }
            // A positional list slice (`$m[0, 1]`) reads the positional
            // captures, `Nil` past the end (#19154); `$m{<a b>}` below reads
            // the named ones.
            (ValueView::Instance { .. }, ValueView::Array(keys, ..))
                if is_positional && target.is_match_instance() =>
            {
                let list_v = target.match_list();
                let items = match list_v.as_ref().map(Value::view) {
                    Some(ValueView::Array(items, ..)) => Some(items),
                    _ => None,
                };
                Value::array(
                    keys.iter()
                        .map(|k| {
                            crate::vm::vm_var_multidim_helpers::index_to_usize(k)
                                .and_then(|i| items.as_ref().and_then(|items| items.get(i)))
                                .cloned()
                                .unwrap_or(Value::NIL)
                        })
                        .collect(),
                )
            }
            (ValueView::Instance { .. }, ValueView::Array(keys, ..))
                if target.is_match_instance() =>
            {
                let named_v = target.match_named();
                if let Some(ValueView::Hash(named)) = named_v.as_ref().map(Value::view) {
                    Value::array(
                        keys.iter()
                            .map(|k| {
                                let key_str = k.to_string_value();
                                named.get(key_str.as_str()).cloned().unwrap_or(Value::NIL)
                            })
                            .collect(),
                    )
                } else {
                    Value::array(vec![Value::NIL; keys.len()])
                }
            }
            (ValueView::Instance { .. }, ValueView::Str(key)) if target.is_match_instance() => {
                target.match_named_capture(key.as_str())
            }
            (ValueView::Instance { .. }, ValueView::Int(i)) if target.is_match_instance() => {
                let list_v = target.match_list();
                if i < 0 {
                    Value::NIL
                } else if let Some(ValueView::Array(items, ..)) = list_v.as_ref().map(Value::view) {
                    items.get(i as usize).cloned().unwrap_or(Value::NIL)
                } else {
                    Value::NIL
                }
            }
            // `Backtrace` is Positional over its frames: `$!.backtrace[0]`,
            // `[*-1]`, `[0..2]` and slices all index the frame list, exactly as
            // list context already does (`runtime::utils::list` unwraps the same
            // `frames` attribute). Rakudo keeps those frames in a List, so an
            // out-of-range index reads back as `Nil` rather than the `Any` an
            // Array would hand out — delegating the whole subscript to the
            // stored `frames` List reproduces every index shape for free
            // instead of re-deriving them per index kind here.
            (
                ValueView::Instance {
                    class_name,
                    attributes,
                    ..
                },
                _,
            ) if is_positional && class_name == crate::sym!("Backtrace") => {
                let frames = attributes
                    .as_map()
                    .get(crate::sym!("frames"))
                    .cloned()
                    .unwrap_or_else(|| Value::array(vec![]));
                let idx_clone = index.clone();
                self.stack.push(frames);
                self.stack.push(idx_clone);
                return self.exec_index_op_with_positional(is_positional);
            }
            // Instance with __baggy_data__: delegate subscript to the inner
            // Bag/Set — unless the class (or a role composed into it) declares
            // its own `AT-KEY`, which owns the subscript and reaches the
            // backing store itself through `nextsame`/`nextcallee`.
            (
                ValueView::Instance {
                    class_name,
                    attributes,
                    ..
                },
                _,
            ) if attributes.contains_key(crate::symbol::wk::baggy_data())
                && !self.has_user_method_including_role(class_name.as_str(), "AT-KEY") =>
            {
                let inner = attributes
                    .as_map()
                    .get(crate::symbol::wk::baggy_data())
                    .unwrap()
                    .clone();
                let idx_clone = index.clone();
                // Re-enter the index logic with the inner bag/set value
                self.stack.push(inner);
                self.stack.push(idx_clone);
                return self.exec_index_op_with_positional(is_positional);
            }
            (ValueView::Instance { class_name, .. }, ValueView::Str(key)) => {
                let cn = class_name.resolve();
                // An `is Array`/`is List` subclass answers a key subscript
                // through `Any.AT-KEY`, whose Failure names the subclass; its
                // backing storage would name `Array` (#19892).
                // TODO: route an explicit `.AT-KEY` on a user instance to
                // `Any.AT-KEY` too (#19942); until then this subscript form
                // answers it here.
                if !self.has_user_method_including_role(&cn, "AT-KEY")
                    && self.delegates_to_array_storage(&target, "AT-KEY")
                {
                    make_assoc_indexing_failure(&cn)
                } else {
                    let result = match self.try_compiled_method_or_interpret(
                        target.clone(),
                        "AT-KEY",
                        vec![Value::str_arc(key.clone())],
                    ) {
                        Ok(v) => v,
                        // If the class actually has an AT-KEY method, an error it
                        // raises (e.g. Hash::Agnostic's stub that throws
                        // X::Hash::NoImplementation) must propagate. Only swallow the
                        // error for an instance with no AT-KEY. The protocol check
                        // below distinguishes a native typed Hash default from an
                        // unsupported associative read.
                        Err(e) if self.has_user_method(&cn, "AT-KEY") => return Err(e),
                        Err(_) => Value::NIL,
                    };
                    // A subclass of a built-in type answers through its payload's
                    // own `AT-KEY` (a `Capture` is not `Associative`, but its
                    // `<key>` is `Nil` for a missing key, as rakudo's).
                    let payload_answers = || {
                        crate::builtins::native_base::redirect(&target, "AT-KEY").is_some_and(
                            |payload| matches!(payload.view(), ValueView::Capture { .. }),
                        )
                    };
                    if result.is_nil()
                        && !self.has_user_method_including_role(&cn, "AT-KEY")
                        && !self.type_matches_value("Associative", &target)
                        && !payload_answers()
                    {
                        make_assoc_indexing_failure(&cn)
                    } else if result.is_nil() {
                        self.typed_container_default(&target)
                    } else {
                        result
                    }
                }
            }
            // A Pair index is passed to a user-defined AT-KEY unchanged. This
            // is the protocol used by associative objects whose key has more
            // than one component (for example Keyring's attribute/label
            // lookup); treating the Pair as an unhandled index silently
            // returned Nil instead of dispatching the method.
            (
                ValueView::Instance { class_name, .. },
                ValueView::Pair(..) | ValueView::ValuePair(..),
            ) => {
                let cn = class_name.resolve();
                let result = match self.try_compiled_method_or_interpret(
                    target.clone(),
                    "AT-KEY",
                    vec![index.clone()],
                ) {
                    Ok(v) => v,
                    Err(e) if self.has_user_method(&cn, "AT-KEY") => return Err(e),
                    Err(_) => Value::NIL,
                };
                if result.is_nil() {
                    self.typed_container_default(&target)
                } else {
                    result
                }
            }
            // Associative objects may use arbitrary objects as keys. Preserve
            // those key values when routing the subscript to AT-KEY; the
            // string-key arm above cannot represent an object-hash lookup and
            // previously made an object-keyed inventory read as Nil even though
            // the equivalent AT-KEY call returned the stored weight. An enum
            // key is an object too (`is Hash[V, SomeEnum]`, #20753).
            (
                ValueView::Instance { class_name, .. },
                ValueView::Package(_)
                | ValueView::Instance { .. }
                | ValueView::Mixin(..)
                | ValueView::Enum { .. },
            ) => {
                let cn = class_name.resolve();
                let result = match self.try_compiled_method_or_interpret(
                    target.clone(),
                    "AT-KEY",
                    vec![index.clone()],
                ) {
                    Ok(v) => v,
                    Err(e) if self.has_user_method(&cn, "AT-KEY") => return Err(e),
                    Err(_) => Value::NIL,
                };
                if result.is_nil() {
                    self.typed_container_default(&target)
                } else {
                    result
                }
            }
            // A `CArray[T]` *native handle* — what `nativecast(CArray[T], $ptr)`
            // returns — is a C pointer, not a Raku array: read element `i` out of
            // native memory. This is the same trust NativeCall already extends to
            // a declared signature (`cstruct_layout::read_field`): a wrong
            // declaration is undefined behaviour in Rakudo too.
            (
                ValueView::Instance {
                    class_name,
                    attributes,
                    ..
                },
                ValueView::Int(i),
            ) if i >= 0
                && attributes.contains_key("address")
                && class_name.as_str().starts_with("CArray[") =>
            {
                let cn = class_name.resolve();
                let elem = cn
                    .strip_prefix("CArray[")
                    .and_then(|s| s.strip_suffix(']'))
                    .unwrap_or_default()
                    .to_string();
                let base = attributes
                    .as_map()
                    .get(crate::sym!("address"))
                    .map(|v| crate::runtime::to_int(v) as usize)
                    .unwrap_or(0);
                match self.native_carray_element(&elem, base, i as usize) {
                    Some(v) => v,
                    None => Value::NIL,
                }
            }
            // `Buf`/`Blob` (and Raku-side `CArray`) element read: decode the one
            // element in place instead of routing through AT-POS method dispatch
            // — which re-resolves the parametrized MRO (`Blob[uint32]`) per
            // access — and `decode_elems`, which decodes the WHOLE buffer into a
            // fresh `Vec<Value>` per access (O(N) per read, O(N^2) for a loop).
            // Same name-is-authoritative trust as the `CArray[T]` native-handle
            // arm above.
            (
                ValueView::Instance {
                    class_name,
                    attributes,
                    ..
                },
                ValueView::Int(i),
            ) if crate::runtime::utils::is_native_elems_class(class_name.as_str())
                && crate::value::value_buf::has_buf_elems(&attributes) =>
            {
                // A `Blob`/`Buf` answers its `AT-POS` row's read (an
                // `X::OutOfRange` failure past a `Blob`'s end, #13312); a
                // Raku-side `CArray` reads `0` past its end.
                if let Some(element) =
                    crate::builtins::method_table::scalars::blob_pos::subscript_at(&target, i)
                {
                    element
                } else if i < 0 {
                    self.typed_container_default(&target)
                } else {
                    crate::value::value_buf::buf_elem_at(&attributes, i as usize)
                        .unwrap_or(Value::int(0))
                }
            }
            (ValueView::Instance { class_name, .. }, ValueView::Int(i)) => {
                let class_name = class_name.resolve();
                let has_user_at_pos = self.has_user_method_including_role(&class_name, "AT-POS");
                let has_user_at_key = self.has_user_method_including_role(&class_name, "AT-KEY");
                let is_positional_type = self.type_matches_value("Positional", &target);
                let has_typed_positional_default = is_positional_type
                    && !has_user_at_pos
                    && !has_user_at_key
                    && self.types.has_container_type_metadata(&target);
                let result = if !is_positional && has_user_at_key {
                    // Curly subscripts use AT-KEY regardless of the key's type.
                    self.try_compiled_method_or_interpret(
                        target.clone(),
                        "AT-KEY",
                        vec![Value::int(i)],
                    )?
                } else if is_positional && has_user_at_pos {
                    // The class's own AT-POS answers, and an exception it
                    // throws (an out-of-range index, `Rake`'s
                    // `X::OutOfRange.new(...).throw`) propagates to the
                    // caller. Swallowing it into Nil made `dies-ok { $o[2] }`
                    // fail and a CATCH around the read resume with Nil.
                    self.try_compiled_method_or_interpret(
                        target.clone(),
                        "AT-POS",
                        vec![as_written.unwrap_or(Value::int(i))],
                    )?
                } else if is_positional && has_typed_positional_default {
                    // A parameterized Array subclass stores its element type
                    // in side metadata rather than in a user AT-POS method.
                    // Any.AT-POS is still the inherited method for ordinary
                    // objects, but typed positional containers must preserve
                    // their element default (e.g. A[Int].new[0] is Int).
                    Value::NIL
                } else if !is_positional && !has_user_at_key {
                    // Native Associatives retain their element defaults;
                    // other objects have no inherited associative default.
                    if self.type_matches_value("Associative", &target) {
                        Value::NIL
                    } else {
                        make_assoc_indexing_failure(&class_name)
                    }
                } else {
                    self.try_compiled_method_or_interpret(
                        target.clone(),
                        "AT-POS",
                        vec![Value::int(i)],
                    )
                    .unwrap_or(Value::NIL)
                };
                if result.is_nil() {
                    self.nil_element_answer(&target, &class_name, true)
                } else {
                    result
                }
            }
            // A non-integer numeric subscript (`@a[1.5]`) on an instance: Raku
            // truncates a fractional Positional subscript to Int at the
            // subscript site regardless of receiver (confirmed against raku:
            // `$obj.AT-POS(1.5)` sees 1.5, but `$obj[1.5]` calls AT-POS with
            // 1 already truncated) — mirror the plain-`Array` truncating arms
            // above instead of forwarding the fractional value.
            (
                ValueView::Instance { class_name, .. },
                ValueView::Num(_) | ValueView::Rat(..) | ValueView::FatRat(..),
            ) => {
                let i = crate::runtime::to_int(&index);
                let class_name = class_name.resolve();
                let has_user_at_pos = self.has_user_method_including_role(&class_name, "AT-POS");
                let has_user_at_key = self.has_user_method_including_role(&class_name, "AT-KEY");
                let is_positional_type = self.type_matches_value("Positional", &target);
                let has_typed_positional_default = is_positional_type
                    && !has_user_at_pos
                    && !has_user_at_key
                    && self.types.has_container_type_metadata(&target);
                let result = if is_positional && !has_user_at_pos && has_user_at_key {
                    self.try_compiled_method_or_interpret(
                        target.clone(),
                        "AT-KEY",
                        vec![Value::int(i)],
                    )
                    .unwrap_or(Value::NIL)
                } else if has_typed_positional_default || (!is_positional && !has_user_at_key) {
                    Value::NIL
                } else {
                    let fallback = target.clone();
                    self.try_compiled_method_or_interpret(
                        target.clone(),
                        "AT-POS",
                        vec![Value::int(i)],
                    )
                    .or_else(|_| {
                        self.try_compiled_method_or_interpret(
                            fallback,
                            "AT-KEY",
                            vec![Value::int(i)],
                        )
                    })
                    .unwrap_or(Value::NIL)
                };
                if result.is_nil() {
                    self.nil_element_answer(&target, &class_name, true)
                } else {
                    result
                }
            }
            // A Range subscript on an instance is a SLICE of `AT-POS` reads, one
            // per index the range names: `$vec[1..2]` is `($vec[1], $vec[2])`.
            // A plain integer Range has cheap bounds; a GenericRange such as
            // `^5` has a Whatever endpoint and must use the normal range
            // materializer instead of being passed as one opaque object to
            // `AT-POS`. The latter is what Array::Agnostic's scalar accessor
            // expects, while a delegated array accessor can handle the Range
            // itself.
            (ValueView::Instance { .. }, _)
                if is_positional
                    && index.is_range()
                    && !crate::runtime::utils::subscript_range_end_unbounded(&index) =>
            {
                let indices = if let Some((start, end, _, excl_end)) = range_params(&index) {
                    let last = if excl_end { end - 1 } else { end };
                    (start.max(0)..=last).map(Value::int).collect::<Vec<_>>()
                } else {
                    crate::runtime::utils::value_to_list(&index)
                };
                // A built-in positional instance (a `Blob`, a `Buf`) answers
                // each read from its `AT-POS` row, as `$b.AT-POS($i)` does
                // through the method op, unless user code overrides it; the
                // compiled-method entry asks no row and fell to the by-name
                // dispatcher once per index (#20195).
                let at_pos = crate::sym!("AT-POS");
                let rows_answer = !self.native_lever_a_user_override_sym(&target, at_pos);
                let mut results = Vec::with_capacity(indices.len());
                for i in indices {
                    let read = match rows_answer
                        .then(|| self.try_native_method(&target, at_pos, std::slice::from_ref(&i)))
                        .flatten()
                    {
                        Some(read) => read,
                        None => {
                            self.try_compiled_method_or_interpret(target.clone(), "AT-POS", vec![i])
                        }
                    };
                    results.push(read.unwrap_or(Value::NIL));
                }
                Value::array_with_kind(
                    crate::gc::Gc::new(crate::value::ArrayData::new(results)),
                    crate::value::ArrayKind::List,
                )
            }
            // An open-ended range on an `is Array` instance reads the elements
            // it holds.
            // Cost: O(n), n = elements read.
            (ValueView::Instance { attributes, .. }, _)
                if is_positional
                    && index.is_range()
                    && attributes.contains_key(crate::symbol::wk::array_storage())
                    && !self.is_user_at_pos_instance(&target) =>
            {
                let elements = attributes
                    .as_map()
                    .get(crate::symbol::wk::array_storage())
                    .map(Value::deref_container)
                    .unwrap_or(Value::NIL);
                self.stack.push(elements);
                self.stack.push(index);
                return self.exec_index_op_with_positional(is_positional);
            }
            // An open-ended range (`$o[1..*]`) on an object with its own
            // `AT-POS` reads until a position does not exist; `Any`'s
            // `EXISTS-POS` knows position 0 only.
            // Cost: O(n) `EXISTS-POS` and `AT-POS` calls, n = positions read.
            (ValueView::Instance { .. }, _)
                if is_positional
                    && index.is_range()
                    && let Some(start) = range_first_position(&index)
                    && self.is_user_at_pos_instance(&target) =>
            {
                let mut position = start.max(0);
                let mut results = Vec::new();
                while self.call_exists_pos(
                    &target,
                    Value::int(position),
                    crate::opcode::SubscriptKind::Positional,
                )? {
                    results.push(self.try_compiled_method_or_interpret(
                        target.clone(),
                        "AT-POS",
                        vec![Value::int(position)],
                    )?);
                    position += 1;
                }
                Value::array_with_kind(
                    crate::gc::Gc::new(crate::value::ArrayData::new(results)),
                    crate::value::ArrayKind::List,
                )
            }
            // Whatever slice on an `is Array` / `is List` subclass instance
            // (`class MA is Array {}; $m[*]`, `Cro::HTTP::MultiValue is List`).
            // Its elements live in the backing `__mutsu_array_storage`, and `*`
            // stands for every index, so expand it against `.elems` and read each
            // one through the storage delegation — the `:exists` adverb path
            // already does exactly this (`instance_exists_pos_result`), which is
            // why `$m[*]:exists` answered while the plain read fell through to
            // Nil.
            //
            // Deliberately NOT extended to every `does Positional` instance: raku
            // answers `Own.new(...)[*]` with a one-element list holding the object
            // itself unless it supplies more than `AT-POS`/`elems`, so a blanket
            // arm would diverge (verified against raku).
            (
                ValueView::Instance {
                    class_name,
                    attributes,
                    ..
                },
                ValueView::Whatever,
            ) if is_positional
                // An object with its own `AT-POS` answers its `.list`, below.
                && !self.has_user_method_including_role(class_name.as_str(), "AT-POS")
                && (attributes.contains_key(crate::symbol::wk::array_storage())
                    || (self.type_matches_value("Positional", &target)
                        && self.has_user_method_including_role(class_name.as_str(), "keys"))) =>
            {
                let elems = self
                    .try_compiled_method_or_interpret(target.clone(), "elems", vec![])
                    .unwrap_or(Value::int(0));
                let len = crate::runtime::to_int(&elems).max(0);
                let mut out = Vec::with_capacity(len as usize);
                for i in 0..len {
                    out.push(
                        self.try_compiled_method_or_interpret(
                            target.clone(),
                            "AT-POS",
                            vec![Value::int(i)],
                        )
                        .unwrap_or(Value::NIL),
                    );
                }
                Value::array_with_kind(
                    crate::gc::Gc::new(crate::value::ArrayData::new(out)),
                    crate::value::ArrayKind::List,
                )
            }
            // A from-the-end index on a richer Positional instance resolves the
            // WhateverCode against `.elems` before dispatching AT-POS. Keep the
            // `keys` guard in step with the `[*]` arm above. A class with its
            // own AT-POS (Trie's `$t[*-1]`) need not do Positional: rakudo's
            // `postcircumfix:<[ ]>` calls `AT-POS(pos(SELF.elems))` on any object.
            (
                ValueView::Instance {
                    class_name,
                    attributes,
                    ..
                },
                ValueView::Sub(_),
            ) if is_positional
                && (attributes.contains_key(crate::symbol::wk::array_storage())
                    || self.has_user_method_including_role(class_name.as_str(), "AT-POS")
                    || (self.type_matches_value("Positional", &target)
                        && self.has_user_method_including_role(class_name.as_str(), "keys"))
                    || self.is_iterator_sequence_instance(&target)) =>
            {
                // A `Sequence` class's `elems` is the delegate's, which reads
                // its iterator; `call_method_with_values` reaches it.
                let len = self.subscripted_elems(&target);
                let resolved = self
                    .eval_whatever_code_index(&index, len)
                    .unwrap_or(Value::NIL);
                self.stack.push(target);
                self.stack.push(resolved);
                return self.exec_index_op_with_positional(is_positional);
            }
            // Whatever slice on a tied Associative instance (`%h is Foo; %h{*}`):
            // enumerate the class's own keys (via its `keys` method) and read each
            // through AT-KEY, mirroring the plain-Hash `(Hash, Whatever)` arm above.
            // Guarded on a user `keys` method so non-Associative instances keep the
            // Nil fallback below.
            // `$obj[*]` on a user class that provides its own `AT-POS` is the
            // object's `.list` (rakudo's `postcircumfix:<[ ]>(\SELF, Whatever:D)`);
            // only a lone Whatever, not one inside a slice (`[*, 1]`, `[(*,)]`).
            // Cost: O(1) dispatch plus the user `list` method.
            // `$buf[*]`: every element. A user's `AT-POS` is the next arm's.
            // Cost: O(n), n = elements.
            (
                ValueView::Instance {
                    class_name,
                    attributes,
                    ..
                },
                ValueView::Whatever,
            ) if is_positional
                && crate::runtime::utils::is_native_elems_class(class_name.as_str())
                && crate::value::value_buf::has_buf_elems(&attributes)
                && !self.has_user_method(class_name.as_str(), "AT-POS") =>
            {
                Value::array(buf_elems(&attributes).unwrap_or_default())
            }
            (
                ValueView::Instance {
                    class_name,
                    attributes,
                    ..
                },
                ValueView::Whatever,
            ) if is_positional
                && class_name.as_str() != "IO::Path::Parts"
                && self.has_user_method_including_role(class_name.as_str(), "AT-POS") =>
            {
                // The `.list` of an `is Array` instance is its storage.
                if let Some(elements) = attributes.as_map().get(crate::symbol::wk::array_storage())
                    && !self.has_user_method_including_role(class_name.as_str(), "list")
                {
                    self.stack.push(elements.deref_container());
                    self.stack.push(index);
                    return self.exec_index_op_with_positional(is_positional);
                }
                self.try_compiled_method_or_interpret(target.clone(), "list", vec![])?
            }
            // `$obj[**]`: the object is one leaf.
            // Cost: O(1).
            (ValueView::Instance { class_name, .. }, ValueView::HyperWhatever)
                if is_positional
                    && self.has_user_method_including_role(class_name.as_str(), "AT-POS") =>
            {
                Value::array_with_kind(
                    crate::gc::Gc::new(crate::value::ArrayData::new(vec![target.clone()])),
                    crate::value::ArrayKind::List,
                )
            }
            (ValueView::Instance { class_name, .. }, ValueView::Whatever)
                if self.has_user_method(class_name.as_str(), "keys") =>
            {
                let keys = self
                    .try_compiled_method_or_interpret(target.clone(), "keys", vec![])
                    .unwrap_or(Value::NIL);
                let results = crate::runtime::utils::value_to_list(&keys)
                    .into_iter()
                    .map(|k| {
                        self.try_compiled_method_or_interpret(target.clone(), "AT-KEY", vec![k])
                            .unwrap_or(Value::NIL)
                    })
                    .collect::<Vec<_>>();
                Value::array(results)
            }
            // Buf/Blob slice by a Range: `$buf[0..7]` / `$buf[2..^5]`. The bytes
            // live in the instance's `bytes` array; a single-Int index is served
            // by `AT-POS` above, but a Range index has no AT-POS arm and would
            // otherwise fall through to Nil. Return the list of bytes in range
            // (Raku yields a List of the byte values).
            (
                ValueView::Instance {
                    class_name,
                    attributes,
                    ..
                },
                ValueView::Range(..)
                | ValueView::RangeExcl(..)
                | ValueView::RangeExclStart(..)
                | ValueView::RangeExclBoth(..),
            ) if crate::runtime::utils::is_native_elems_class(class_name.as_str()) => {
                if let Some(bytes) = buf_elems(&attributes) {
                    let len = bytes.len() as i64;
                    let (start, end_incl) = match index.view() {
                        ValueView::Range(a, b) => (
                            a,
                            if crate::vm::vm_var_ops::range_end_is_unbounded(b) {
                                len - 1
                            } else {
                                b
                            },
                        ),
                        ValueView::RangeExcl(a, b) => (
                            a,
                            if crate::vm::vm_var_ops::range_end_is_unbounded(b) {
                                len - 1
                            } else {
                                b - 1
                            },
                        ),
                        ValueView::RangeExclStart(a, b) => (
                            a + 1,
                            if crate::vm::vm_var_ops::range_end_is_unbounded(b) {
                                len - 1
                            } else {
                                b
                            },
                        ),
                        ValueView::RangeExclBoth(a, b) => (
                            a + 1,
                            if crate::vm::vm_var_ops::range_end_is_unbounded(b) {
                                len - 1
                            } else {
                                b - 1
                            },
                        ),
                        _ => unreachable!(),
                    };
                    let start = start.max(0);
                    let mut slice = Vec::new();
                    let mut i = start;
                    while i <= end_incl {
                        if i >= 0 && i < len {
                            slice.push(bytes[i as usize].clone());
                        }
                        i += 1;
                    }
                    Value::array(slice)
                } else {
                    Value::NIL
                }
            }
            (ValueView::Instance { .. }, ValueView::Array(keys, ..)) => {
                let mut results = Vec::with_capacity(keys.len());
                for k in keys.iter() {
                    // An index element that arrives in its variable's
                    // container (`$o[($p,)]`) is classified by the value it
                    // holds, or an `Int` index read as a key (#21478).
                    let k = &k.deref_container();
                    let value = match k.view() {
                        // A Whatever among a slice's indices (`$o[*, 1]`, `$o[(*,)]`)
                        // reads every element of an object with its own `AT-POS`,
                        // as one nested list, like `$o[^$o.elems]`.
                        ValueView::Whatever
                            if is_positional && self.is_user_at_pos_instance(&target) =>
                        {
                            let len = self.subscripted_elems(&target);
                            let mut all = Vec::with_capacity(len as usize);
                            for i in 0..len {
                                all.push(
                                    self.try_compiled_method_or_interpret(
                                        target.clone(),
                                        "AT-POS",
                                        vec![Value::int(i)],
                                    )?
                                    .deref_container(),
                                );
                            }
                            Value::array(all)
                        }
                        // Any other index of an object with its own `AT-POS`
                        // is a subscript of its own.
                        _ if is_positional && self.is_user_at_pos_instance(&target) => {
                            self.stack.push(target.clone());
                            self.stack.push(k.clone());
                            self.exec_index_op_with_positional(true)?;
                            self.stack.pop().unwrap_or(Value::NIL)
                        }
                        // A WhateverCode among a Blob/Buf slice's indices
                        // (`$buf[1, *-1]`) resolves against the buffer's
                        // length, as the single-index form does. A nested
                        // list (`$buf[(1, 0), 0]`) selects a nested list.
                        ValueView::Sub(_)
                        | ValueView::Array(..)
                        | ValueView::Whatever
                        | ValueView::Range(..)
                        | ValueView::RangeExcl(..)
                        | ValueView::RangeExclStart(..)
                        | ValueView::RangeExclBoth(..)
                            if is_positional
                                && (matches!(target.view(), ValueView::Instance { class_name, .. }
                                    if crate::runtime::utils::is_native_elems_class(class_name.as_str()))
                                    || matches!(target.view(), ValueView::Instance { attributes, .. }
                                        if attributes.contains_key(crate::symbol::wk::array_storage()))) =>
                        {
                            self.stack.push(target.clone());
                            self.stack.push(k.clone());
                            self.exec_index_op_with_positional(is_positional)?;
                            self.stack.pop().unwrap_or(Value::NIL)
                        }
                        // `$h{1, 2}` of an `is Hash` object: numbers are keys.
                        ValueView::Int(_) | ValueView::Num(_)
                            if !is_positional
                                && matches!(target.view(), ValueView::Instance { attributes, .. }
                                    if attributes.contains_key(crate::symbol::wk::hash_storage())) =>
                        {
                            self.try_compiled_method_or_interpret(
                                target.clone(),
                                "AT-KEY",
                                vec![k.clone()],
                            )?
                        }
                        ValueView::Int(_)
                        | ValueView::Num(_)
                        | ValueView::Range(_, _)
                        | ValueView::RangeExcl(_, _)
                        | ValueView::Whatever
                        | ValueView::Sub(_)
                        | ValueView::WeakSub(_) => self
                            .try_compiled_method_or_interpret(
                                target.clone(),
                                "AT-POS",
                                vec![k.clone()],
                            )
                            .or_else(|_| {
                                self.try_compiled_method_or_interpret(
                                    target.clone(),
                                    "AT-KEY",
                                    vec![k.clone()],
                                )
                            })
                            .unwrap_or(Value::NIL),
                        _ => self
                            .try_compiled_method_or_interpret(
                                target.clone(),
                                "AT-KEY",
                                vec![k.clone()],
                            )
                            .unwrap_or(Value::NIL),
                    };
                    results.push(value);
                }
                Value::array(results)
            }
            // A from-the-end index on a role-punned Positional value must be
            // evaluated against the role's element count before dispatching
            // AT-POS. Without this, `Series[*-1]` passed the WhateverCode
            // object directly to the role method and returned the whole
            // object instead of its final element.
            (ValueView::Mixin(..), ValueView::Sub(_)) if is_positional => {
                let len = self.subscripted_elems(&target);
                let resolved = self
                    .eval_whatever_code_index(&index, len)
                    .unwrap_or(Value::NIL);
                self.stack.push(target);
                self.stack.push(resolved);
                return self.exec_index_op_with_positional(is_positional);
            }
            (ValueView::Mixin(..), ValueView::Str(key)) => {
                let default = self.typed_container_default(&target);
                // Propagate a genuine exception thrown by a mixed-in role's
                // `AT-KEY` override (e.g. `Hash::Restricted`'s `nono(...)`
                // die for a disallowed key) instead of swallowing it into
                // `Nil` — that swallowing previously made every subscript on
                // a role-restricted Hash silently succeed with `Nil` rather
                // than dying, defeating the whole restriction. An `AT-KEY`
                // that legitimately returns `Nil` (a missing key on a plain
                // Mixin with no restriction) is unaffected: `?` only
                // short-circuits on `Err`, not on an `Ok(Value::NIL)`.
                // An rvalue subscript reads the element: `AT-KEY` may answer
                // the element's container (a native Hash inside the mixin
                // does), and the value is what the read produces.
                let result = self
                    .try_compiled_method_or_interpret(
                        target.clone(),
                        "AT-KEY",
                        vec![Value::str_arc(key.clone())],
                    )?
                    .deref_container();
                if result.is_nil() { default } else { result }
            }
            // An allomorph is a scalar, whatever the key: `<42>{0}`.
            (ValueView::Mixin(..), _)
                if !is_positional && crate::value::types::is_plain_allomorph(&target) =>
            {
                let refused = || crate::runtime::any_at_key_value(&target);
                match index.view() {
                    ValueView::Array(keys, kind) if !kind.is_itemized() => {
                        Value::array(keys.iter().map(|_| refused()).collect())
                    }
                    ValueView::Whatever => Value::array(vec![refused()]),
                    _ => refused(),
                }
            }
            // A role-punned Positional value is represented as a Mixin rather
            // than an Instance.  Keep the same slice semantics as the class
            // path below: a Range subscript is a series of scalar AT-POS
            // calls, not one direct AT-POS call with the Range object.
            (ValueView::Mixin(inner, _), _)
                if is_positional
                    && let Some((start, end, _, excl_end)) = range_params(&index)
                    && !crate::vm::vm_var_ops::range_end_is_unbounded(end) =>
            {
                // A role's own `AT-POS` answers each index (#21304); without
                // one, an inner positional slices natively.
                if !self.types.mixin_composes_method(&target, "AT-POS")
                    && matches!(
                        inner.view(),
                        ValueView::Array(..)
                            | ValueView::LazyList(_)
                            | ValueView::Seq(_)
                            | ValueView::Slip(_)
                            | ValueView::Range(..)
                            | ValueView::RangeExcl(..)
                            | ValueView::RangeExclStart(..)
                            | ValueView::RangeExclBoth(..)
                            | ValueView::GenericRange { .. }
                    )
                {
                    let inner = inner.as_ref().clone();
                    self.stack.push(inner);
                    self.stack.push(index);
                    return self.exec_index_op_with_positional(is_positional);
                }
                let last = if excl_end { end - 1 } else { end };
                let mut results = Vec::new();
                for i in start.max(0)..=last {
                    results.push(
                        self.try_compiled_method_or_interpret(
                            target.clone(),
                            "AT-POS",
                            vec![Value::int(i)],
                        )
                        .unwrap_or(Value::NIL),
                    );
                }
                Value::array_with_kind(
                    crate::gc::Gc::new(crate::value::ArrayData::new(results)),
                    crate::value::ArrayKind::List,
                )
            }
            // `*` on a role-punned Positional value likewise expands against
            // its elems and reads one element at a time.  A Mixin around an
            // ordinary positional value keeps the inner value's native slice
            // behavior when the role supplies no delegated AT-POS.
            (ValueView::Mixin(inner, mixins), ValueView::Whatever) if is_positional => {
                if self
                    .types
                    .delegated_role_attr_value_from_mixins(mixins, "AT-POS")
                    .is_none()
                    && matches!(
                        inner.view(),
                        ValueView::Array(..)
                            | ValueView::LazyList(_)
                            | ValueView::Slip(_)
                            | ValueView::Range(..)
                            | ValueView::RangeExcl(..)
                            | ValueView::RangeExclStart(..)
                            | ValueView::RangeExclBoth(..)
                            | ValueView::GenericRange { .. }
                    )
                {
                    let inner = inner.as_ref().clone();
                    self.stack.push(inner);
                    self.stack.push(index);
                    return self.exec_index_op_with_positional(is_positional);
                }
                let elems = self
                    .try_compiled_method_or_interpret(target.clone(), "elems", vec![])
                    .unwrap_or(Value::int(0));
                let len = crate::runtime::to_int(&elems).max(0);
                let mut results = Vec::with_capacity(len as usize);
                for i in 0..len {
                    // Keep the role-punned receiver, not just its backing
                    // instance: attribute access inside the user overload
                    // must see the mixin's current role-attribute overrides.
                    let dispatch_target = target.clone();
                    let args = vec![dispatch_target, Value::int(i)];
                    let value = if let Some(def) = self
                        .resolve_function_with_types("postcircumfix:<[ ]>", &args)
                        .ok()
                        .flatten()
                    {
                        self.call_user_subscript(&def, args)?
                    } else {
                        self.try_compiled_method_or_interpret(
                            target.clone(),
                            "AT-POS",
                            vec![Value::int(i)],
                        )
                        .unwrap_or(Value::NIL)
                    };
                    results.push(value);
                }
                let value_type = results.first().and_then(|value| match value.view() {
                    ValueView::Instance { class_name, .. } => Some(class_name.resolve()),
                    ValueView::Mixin(inner, _) => match inner.view() {
                        ValueView::Instance { class_name, .. } => Some(class_name.resolve()),
                        _ => None,
                    },
                    _ => None,
                });
                let declared_type = value_type.as_ref().map(|name| format!("Array[{name}]"));
                let mut data = crate::value::ArrayData::new(results);
                data.value_type = value_type;
                data.declared_type = declared_type;
                Value::array_with_kind(crate::gc::Gc::new(data), crate::value::ArrayKind::Array)
            }
            // An associative subscript with an `Int` key (`%h{42}` on a hash a
            // role was mixed into) is `AT-KEY`, never a positional index.
            (ValueView::Mixin(inner, _), ValueView::Int(_))
                if !is_positional && matches!(inner.view(), ValueView::Hash(_)) =>
            {
                let default = self.typed_container_default(&target);
                let result = self
                    .try_compiled_method_or_interpret(
                        target.clone(),
                        "AT-KEY",
                        vec![index.clone()],
                    )?
                    .deref_container();
                if result.is_nil() { default } else { result }
            }
            // A role that declares its own `AT-POS` owns a positional
            // subscript of the value it was mixed into (#21304), as a role's
            // `AT-KEY` owns an associative one.
            (ValueView::Mixin(..), ValueView::Int(_))
                if is_positional && self.types.mixin_composes_method(&target, "AT-POS") =>
            {
                let default = self.typed_container_default(&target);
                let result = self
                    .read_role_at_pos(target.clone(), as_written.unwrap_or_else(|| index.clone()))?
                    .deref_container();
                if result.is_nil() { default } else { result }
            }
            (ValueView::Mixin(inner, _), ValueView::Int(i)) => {
                if let ValueView::Mixin(_, mixins) = target.view()
                    && let Some(attr_value) = self
                        .types
                        .delegated_role_attr_value_from_mixins(mixins, "AT-POS")
                {
                    self.stack.push(attr_value);
                    self.stack.push(Value::int(i));
                    self.exec_index_op_with_positional(is_positional)?;
                    let result = self.stack.pop().unwrap_or(Value::NIL);
                    if !result.is_nil() {
                        result
                    } else {
                        self.typed_container_default(&target)
                    }
                } else if matches!(
                    inner.view(),
                    ValueView::Array(..)
                        | ValueView::LazyList(_)
                        | ValueView::Seq(_)
                        | ValueView::Slip(_)
                        | ValueView::Range(..)
                        | ValueView::RangeExcl(..)
                        | ValueView::RangeExclStart(..)
                        | ValueView::RangeExclBoth(..)
                        | ValueView::GenericRange { .. }
                ) {
                    // A role mixed into a positional value (`(^Inf) but role {}`,
                    // `[1,2] but R`) that supplies no AT-POS keeps the inner
                    // value's indexing — delegate straight to the inner container.
                    let inner = inner.as_ref().clone();
                    self.stack.push(inner);
                    self.stack.push(Value::int(i));
                    self.exec_index_op_with_positional(is_positional)?;
                    self.stack.pop().unwrap_or(Value::NIL)
                } else if i == 0
                    && matches!(
                        inner.view(),
                        ValueView::Int(_)
                            | ValueView::BigInt(_)
                            | ValueView::Num(_)
                            | ValueView::Str(_)
                            | ValueView::Bool(_)
                            | ValueView::Rat(..)
                            | ValueView::FatRat(..)
                            | ValueView::Complex(..)
                    )
                    && !self.types.mixin_composes_method(&target, "AT-POS")
                    && !self.types.mixin_composes_method(&target, "AT-KEY")
                {
                    // `Any.AT-POS(0)` is the invocant: a role mixed into a
                    // scalar keeps its mixin (`$str-but-R[0].type`).
                    target.clone()
                } else {
                    let default = self.typed_container_default(&target);
                    let fallback = target.clone();
                    let result = self
                        .try_compiled_method_or_interpret(
                            target.clone(),
                            "AT-POS",
                            vec![Value::int(i)],
                        )
                        .or_else(|_| {
                            self.try_compiled_method_or_interpret(
                                fallback,
                                "AT-KEY",
                                vec![Value::int(i)],
                            )
                        })
                        .unwrap_or(Value::NIL);
                    if result.is_nil() { default } else { result }
                }
            }
            // An object-hash key is an arbitrary object, not a `Str`: a type
            // object (`$conv{Str}` on a `%!c{Mu:U}` delegate) or an instance.
            // Only the `Str` arm above dispatched `AT-KEY`, so those subscripts
            // used to read as `Nil`. The delegate hash owns the keying rule, so
            // hand it the key object untouched.
            (
                ValueView::Mixin(..),
                ValueView::Package(_) | ValueView::Instance { .. } | ValueView::Mixin(..),
            ) if !is_positional => {
                let default = self.typed_container_default(&target);
                let result = self
                    .try_compiled_method_or_interpret(target.clone(), "AT-KEY", vec![index.clone()])
                    .unwrap_or(Value::NIL);
                if result.is_nil() { default } else { result }
            }
            (ValueView::Mixin(..), ValueView::Array(keys, ..)) => {
                let mut results = Vec::with_capacity(keys.len());
                let delegated_attr: Option<Value> =
                    if let ValueView::Mixin(_, mixins) = target.view() {
                        self.types
                            .delegated_role_attr_value_from_mixins(mixins, "AT-POS")
                    } else {
                        None
                    };
                for k in keys.iter() {
                    let k = if matches!(k.view(), ValueView::ContainerRef(_)) {
                        k.deref_container()
                    } else {
                        k.clone()
                    };
                    let value = match (&delegated_attr, k.view()) {
                        (
                            Some(attr_value),
                            ValueView::Int(_)
                            | ValueView::Num(_)
                            | ValueView::Range(_, _)
                            | ValueView::RangeExcl(_, _)
                            | ValueView::Whatever
                            | ValueView::Sub(_)
                            | ValueView::WeakSub(_),
                        ) => {
                            self.stack.push(attr_value.clone());
                            self.stack.push(k.clone());
                            self.exec_index_op_with_positional(is_positional)?;
                            self.stack.pop().unwrap_or(Value::NIL)
                        }
                        _ => match k.view() {
                            _ if is_positional
                                && crate::vm::vm_positional_index_key::is_int_as_written(&k) =>
                            {
                                self.stack.push(target.clone());
                                self.stack.push(k);
                                self.exec_index_op_with_positional(true)?;
                                self.stack.pop().unwrap_or(Value::NIL)
                            }
                            ValueView::Int(_)
                            | ValueView::Num(_)
                            | ValueView::Range(_, _)
                            | ValueView::RangeExcl(_, _)
                            | ValueView::Whatever
                            | ValueView::Sub(_)
                            | ValueView::WeakSub(_) => {
                                if is_positional {
                                    self.stack.push(target.clone());
                                    self.stack.push(k.clone());
                                    self.exec_index_op_with_positional(true)?;
                                    self.stack.pop().unwrap_or(Value::NIL)
                                } else {
                                    self.try_compiled_method_or_interpret(
                                        target.clone(),
                                        "AT-POS",
                                        vec![k.clone()],
                                    )
                                    .or_else(|_| {
                                        self.try_compiled_method_or_interpret(
                                            target.clone(),
                                            "AT-KEY",
                                            vec![k.clone()],
                                        )
                                    })
                                    .unwrap_or(Value::NIL)
                                }
                            }
                            _ => self
                                .try_compiled_method_or_interpret(
                                    target.clone(),
                                    "AT-KEY",
                                    vec![k.clone()],
                                )
                                .unwrap_or(Value::NIL),
                        },
                    };
                    results.push(value);
                }
                Value::array(results)
            }
            (ValueView::Str(_), ValueView::Str(_)) => {
                let mut attrs = std::collections::HashMap::new();
                attrs.insert(
                    "message".to_string(),
                    Value::str_from("Type Str does not support associative indexing."),
                );
                let ex = Value::make_instance(crate::sym!("X::AdHoc"), attrs);
                let mut failure_attrs = std::collections::HashMap::new();
                failure_attrs.insert("exception".to_string(), ex);
                crate::value::failure_class::new_failure(failure_attrs)
            }
            (ValueView::Set(s, _), ValueView::Array(keys, ..)) => Value::array(
                keys.iter()
                    .map(|k| {
                        let (key, _) = crate::runtime::utils::quanthash_elem_entry(k);
                        Value::truth(s.contains(&key))
                    })
                    .collect(),
            ),
            // `%set{*}` returns all values (each element's membership is True).
            (ValueView::Set(s, _), ValueView::Whatever) => {
                Value::array(s.iter().map(|_| Value::truth(true)).collect())
            }
            (ValueView::Set(s, _), _) => {
                let (key, _) = crate::runtime::utils::quanthash_elem_entry(&index);
                Value::truth(s.contains(&key))
            }
            (ValueView::Bag(b, _), ValueView::Array(keys, ..)) => Value::array(
                keys.iter()
                    .map(|k| {
                        let (key, _) = crate::runtime::utils::quanthash_elem_entry(k);
                        Value::from_bigint(b.get(&key).cloned().unwrap_or_default())
                    })
                    .collect(),
            ),
            // `%bag{*}` returns all values (the element weights/counts).
            (ValueView::Bag(b, _), ValueView::Whatever) => {
                Value::array(b.values().map(|c| Value::from_bigint(c.clone())).collect())
            }
            (ValueView::Bag(b, _), _) => {
                let (key, _) = crate::runtime::utils::quanthash_elem_entry(&index);
                Value::from_bigint(b.get(&key).cloned().unwrap_or_default())
            }
            (ValueView::Mix(m, _), ValueView::Array(keys, ..)) => Value::array(
                keys.iter()
                    .map(|k| {
                        let (key, _) = crate::runtime::utils::quanthash_elem_entry(k);
                        crate::vm::vm_var_delete_ops::mix_weight_as_value(
                            m.get(&key).cloned().unwrap_or_default(),
                        )
                    })
                    .collect(),
            ),
            // `%mix{*}` returns all values (the element weights).
            (ValueView::Mix(m, _), ValueView::Whatever) => Value::array(
                m.values()
                    .map(|w| crate::vm::vm_var_delete_ops::mix_weight_as_value(w.clone()))
                    .collect(),
            ),
            (ValueView::Mix(m, _), _) => {
                let (key, _) = crate::runtime::utils::quanthash_elem_entry(&index);
                crate::vm::vm_var_delete_ops::mix_weight_as_value(
                    m.get(&key).cloned().unwrap_or_default(),
                )
            }
            // Range indexing (supports infinite ranges)
            (_, ValueView::Int(i)) if target.is_range() => {
                let range = &target;
                if let Some((start, end, _excl_start, excl_end)) = range_params(range) {
                    if i < 0 {
                        Value::NIL
                    } else {
                        int_range_element(range, start, int_range_last(range, end, excl_end), i)
                    }
                } else {
                    let items = crate::runtime::utils::value_to_list(range);
                    if i < 0 {
                        Value::NIL
                    } else {
                        items.get(i as usize).cloned().unwrap_or(Value::NIL)
                    }
                }
            }
            // WhateverCode index on Range: (1..8)[*-1]
            (_, ValueView::Sub(data)) if target.is_range() => {
                let range = &target;
                let len = crate::runtime::Interpreter::range_elems_f64(range) as i64;
                let idx = self.call_subscript_code_checked(&data, len)?;
                crate::vm::vm_var_ops::throw_if_failure(&idx)?;
                // A block returning a Range or a list of indices (e.g. `{0,1}`)
                // slices the range's materialized elements.
                if idx.is_range() || idx.as_list_items().is_some() {
                    check_computed_positions(&idx)?;
                    self.slice_of_range(range, &idx, is_positional)?
                } else {
                    let i = match idx.view() {
                        ValueView::Int(i) => Some(i),
                        ValueView::Num(n) => Some(n as i64),
                        _ => None,
                    };
                    match i {
                        Some(i) if i >= 0 => {
                            if let Some((start, end, _excl_start, excl_end)) = range_params(range) {
                                int_range_element(
                                    range,
                                    start,
                                    int_range_last(range, end, excl_end),
                                    i,
                                )
                            } else {
                                let items = crate::runtime::utils::value_to_list(range);
                                items.get(i as usize).cloned().unwrap_or(Value::NIL)
                            }
                        }
                        Some(i) if i < 0 => make_out_of_range_failure(i),
                        _ => Value::NIL,
                    }
                }
            }
            // Every element of a Range: a List for `*`, a Seq for `**`.
            (_, ValueView::Whatever) if target.is_range() => {
                self.try_compiled_method_or_interpret(target.clone(), "List", Vec::new())?
            }
            (_, ValueView::HyperWhatever) if target.is_range() => {
                self.try_compiled_method_or_interpret(target.clone(), "Seq", Vec::new())?
            }
            _ if target.is_range() && (index.is_range() || index.as_list_items().is_some()) => {
                self.slice_of_range(&target, &index, is_positional)?
            }
            // WhateverCode index: @a[*-1] → evaluate the lambda with array length
            (ValueView::Array(items, is_arr), ValueView::Sub(data)) => {
                let len = items.len() as i64;
                // The closure's own exception (`@a[-> $n { die }]`) and a Failure
                // it returns (`@a[$i % *]` over an empty array) propagate, as in
                // rakudo, instead of reading as `Nil`.
                let idx = self.call_subscript_code_checked(&data, len)?;
                crate::vm::vm_var_ops::throw_if_failure(&idx)?;
                // If the block returned a Range or a list of indices (e.g. `{0,1}`
                // returns the List `(0,1)`), use every element as a slice index.
                if idx.is_range() || idx.as_list_items().is_some() {
                    check_computed_positions(&idx)?;
                    self.stack.push(target.clone());
                    self.stack.push(idx);
                    return self.exec_index_op_with_positional(is_positional);
                } else {
                    let i = match idx.view() {
                        ValueView::Int(i) => Some(i),
                        ValueView::Num(n) => Some(n as i64),
                        ValueView::Rat(n, d) => {
                            if d != 0 {
                                Some((crate::value::rat_to_f64(n, d)).floor() as i64)
                            } else {
                                None
                            }
                        }
                        _ => None,
                    };
                    match i {
                        Some(i) if i >= 0 => {
                            let default = self.typed_container_default(&Value::array_with_kind(
                                items.clone(),
                                is_arr,
                            ));
                            self.resolve_array_entry(&items, is_arr, i as usize, default)
                        }
                        Some(i) if i < 0 => make_out_of_range_failure(i),
                        _ => Value::NIL,
                    }
                }
            }
            // WhateverCode index on Instance (e.g. Buf): $buf[*-1]
            (
                ValueView::Instance {
                    class_name,
                    attributes,
                    ..
                },
                ValueView::Sub(data),
            ) => {
                // Get element count from the instance. Buf/Blob count their
                // bytes; a Match (and other positional instances) count their
                // `list` of positional captures so `$/[*-1]` resolves `*-1` to
                // the last capture (`m/ (\d) <?{ $/[*-1] < 5 }> /`).
                let len = if crate::runtime::utils::is_native_elems_class(class_name.as_str()) {
                    buf_len_or_zero(&attributes) as i64
                } else if let Some(ValueView::Array(list, ..)) = attributes
                    .as_map()
                    .get(crate::sym!("list"))
                    .map(Value::view)
                {
                    list.len() as i64
                } else {
                    0
                };
                let idx = self.call_subscript_code_checked(&data, len)?;
                crate::vm::vm_var_ops::throw_if_failure(&idx)?;
                // A WhateverCode that names a slice (`$buf[1..*-2]`,
                // `$buf[*-3..*-1]`) is the slice its value names: index
                // again with that Range or list.
                if idx.is_range() || idx.as_list_items().is_some() {
                    check_computed_positions(&idx)?;
                    self.stack.push(target.clone());
                    self.stack.push(idx);
                    return self.exec_index_op_with_positional(is_positional);
                }
                let i = match idx.view() {
                    ValueView::Int(i) => Some(i),
                    ValueView::Num(n) => Some(n as i64),
                    ValueView::Rat(n, d) => {
                        if d != 0 {
                            Some((crate::value::rat_to_f64(n, d)).floor() as i64)
                        } else {
                            None
                        }
                    }
                    _ => None,
                };
                match i {
                    Some(i) if i >= 0 => {
                        let map = attributes.as_map();
                        if let Some(bytes) = buf_elems_in(&map) {
                            bytes.get(i as usize).cloned().unwrap_or(Value::NIL)
                        } else if let Some(ValueView::Array(list, ..)) =
                            map.get("list").map(Value::view)
                        {
                            // Match positional capture (`$/[*-1]`).
                            list.get(i as usize).cloned().unwrap_or(Value::NIL)
                        } else {
                            Value::NIL
                        }
                    }
                    Some(i)
                        if crate::runtime::utils::is_native_elems_class(class_name.as_str()) =>
                    {
                        RuntimeError::out_of_range_failure(
                            "Effective index",
                            Value::int(i),
                            &format!("0..{}", len - 1),
                        )
                    }
                    // `$/[*-1]` past the first positional capture.
                    Some(i) if target.is_match_instance() => make_out_of_range_failure(i),
                    _ => Value::NIL,
                }
            }
            // GenericRange with WhateverCode endpoint: @a[0..*-2]
            (
                ValueView::Array(items, ..),
                ValueView::GenericRange {
                    start,
                    end,
                    excl_start,
                    excl_end,
                },
            ) => {
                let len = items.len() as i64;
                let mut resolve_endpoint = |val: &Value| -> f64 {
                    match val.view() {
                        ValueView::Whatever => len as f64,
                        ValueView::Sub(data) => {
                            let result = self.call_subscript_code(&data, len);
                            match result.view() {
                                ValueView::Int(i) => i as f64,
                                _ => 0.0,
                            }
                        }
                        _ => generic_range_endpoint_as_f64(val),
                    }
                };
                let (s, e) = generic_range_window(
                    resolve_endpoint(start),
                    resolve_endpoint(end),
                    excl_start,
                    excl_end,
                );
                let actual_start = s.max(0) as usize;
                let actual_end = e.max(0) as usize;
                let actual_end = actual_end.min(items.len());
                let slice = if actual_start >= actual_end {
                    Vec::new()
                } else {
                    items[actual_start..actual_end].to_vec()
                };
                Value::array(slice)
            }
            // Uni/NFC/NFD/NFKC/NFKD indexing: returns integer codepoint values
            (ValueView::Uni(codepoints), _) if is_positional => {
                self.uni_positional_read(codepoints, &index)?
            }
            // Capture indexing: $capture<key> (named) or $capture[idx] (positional)
            (
                ValueView::Capture {
                    positional: _,
                    named,
                },
                ValueView::Str(key),
            ) => named.get(key.as_str()).cloned().unwrap_or(Value::NIL),
            // `$capture<a b>`: one named argument per key, `Nil` for a missing one.
            (ValueView::Capture { named, .. }, ValueView::Array(keys, kind))
                if !is_positional && !kind.is_itemized() =>
            {
                Value::array(
                    keys.iter()
                        .map(|key| {
                            named
                                .get(&key.to_string_value())
                                .cloned()
                                .unwrap_or(Value::NIL)
                        })
                        .collect(),
                )
            }
            // `$capture{*}`: one value per key; a positional one is no key of
            // the named part, so it answers `Nil`.
            (ValueView::Capture { positional, named }, ValueView::Whatever) if !is_positional => {
                let mut values = vec![Value::NIL; positional.len()];
                values.extend(named.values().cloned());
                Value::array(values)
            }
            (ValueView::Capture { positional, .. }, ValueView::Int(i)) => {
                if i < 0 {
                    Value::NIL
                } else {
                    positional.get(i as usize).cloned().unwrap_or(Value::NIL)
                }
            }
            // Mu type object does not support postcircumfix { }
            (ValueView::Package(name), _) if !is_positional && name.as_str() == "Mu" => {
                return Err(RuntimeError::typed(
                    "X::Multi::NoMatch",
                    [(
                        "message".to_string(),
                        Value::str("Cannot resolve caller postcircumfix:<{ }>(Mu:U)".to_string()),
                    )]
                    .into_iter()
                    .collect(),
                ));
            }
            // Role parameterization: e.g. R1[C1] → ParametricRole
            (ValueView::Package(name), _) if self.types.is_role(name.as_str()) => {
                // Only a comma list spreads into several type arguments
                // (`R[Int, Str]`). An itemized array is ONE argument —
                // `R[[1, 2]]` parameterises `role R[@l]` with `[1, 2]`, and
                // spreading it made that two arguments, which then matched no
                // candidate's arity at all.
                //
                // A Slip spreads into the argument list, wherever it appears:
                // `R[|@a]` is `R[1, 2]`, and `R[|()]` passes no arguments at all
                // and is `R` itself, so the role's parameter defaults apply
                // (MergeOrderedSeqs builds `R[|($_ with $before)]`). Leaving the
                // empty Slip as one argument bound it to the role's `$before`
                // and every attribute default derived from it went missing.
                let spread = |v: &Value, out: &mut Vec<Value>| match v.view() {
                    ValueView::Slip(items) => out.extend(items.iter().cloned()),
                    // The role takes the value of a variable (`R[$t]`).
                    _ => out.push(v.deref_container()),
                };
                let mut type_args = Vec::new();
                match index.view() {
                    ValueView::Array(items, crate::value::ArrayKind::List) => {
                        for item in items.iter() {
                            spread(item, &mut type_args);
                        }
                    }
                    _ => spread(&index, &mut type_args),
                }
                if type_args.is_empty() {
                    Value::package(name)
                } else {
                    // Rakudo selects the parametric role variant when the
                    // type is parameterized: arguments no candidate's
                    // signature accepts (`R[Any:D]` given `Int`) throw
                    // X::Role::Parametric::NoSuchCandidate right here.
                    self.resolve_role_candidate_with_args(name.as_str(), Some(&type_args))?;
                    Value::parametric_role(name, type_args)
                }
            }
            // Non-positional subscript (`<key>` / word-list `<a b c>`) of ANY
            // bare type object -- not just `Any` -- returns Any per Raku spec
            // (S09/autovivification) rather than being misread as `Type[...]`
            // parameterization sugar (#8295). `<...>`/`«...»` is always the
            // postcircumfix word-list subscript; only `[...]` (`is_positional`)
            // is genuine parameterization syntax. Verified against rakudo:
            // `Array<Int>`/`C<Int>` (a plain, even non-parametric, class) both
            // give `Any`, matching the bare-`Any`-object case this arm used to
            // be restricted to; a *role* is the one receiver whose own
            // parametric-dispatch machinery treats `<...>` and `[...]`
            // identically, which is why the role arm above already runs first
            // and is unconditional on `is_positional`.
            // `Hash[Int]<k>` is `Int`, what a missing element of one is.
            (ValueView::Package(_), idx) if !is_positional => {
                let missing = self.missing_value_of_type(&target);
                // A SLICE of keys answers a matching-length list of Any, exactly
                // like the positional arm below: `my $h; $h<a b c>` is
                // `(Any, Any, Any)` in raku, and collapsing it to a single `Any`
                // lost the slice's arity — which a hyper assignment
                // (`$h<a b c> »=» 42`) needs to know how many slots it is
                // distributing over.
                match idx {
                    ValueView::Array(items, kind) if !kind.is_itemized() => {
                        Value::array(items.iter().map(|_| missing.clone()).collect())
                    }
                    _ => missing,
                }
            }
            // Parameterizing a user-declared class / package / module that is NOT
            // parametric throws X::NotParametric. Roles (handled above), built-in
            // container types, and subclasses of them DO accept `[T]`.
            (ValueView::Package(name), _) if self.is_non_parametric_type(name.as_str()) => {
                return Err(crate::runtime::runtime_class_query::not_parametric_error(
                    name,
                ));
            }
            // Type parameterization: e.g. Array[Int] or Hash[Int,Str]
            (ValueView::Package(name), _) => {
                let type_args = match index.view() {
                    ValueView::Array(items, ..) => items.as_ref().clone(),
                    _ => crate::value::ArrayData::new(vec![index.clone()]),
                };
                let type_args =
                    self.accepted_container_type_args(name.as_str(), type_args.to_vec())?;
                let args = type_args
                    .into_iter()
                    .map(|v| match v.view() {
                        // A package-scoped enum is named by its declared name here, as
                        // its own `.^name` and `Array[E]` of a declared container are.
                        // A lexical type keeps its storage name, which is what
                        // tells `Array[C]` from the `Array[C]` of another
                        // scope's `C` (#23149); displays strip it.
                        ValueView::Package(name) => {
                            let key = name.as_str();
                            if key.contains('\u{0}')
                                && crate::value::enum_display_name(key).is_none()
                            {
                                key.to_string()
                            } else {
                                crate::value::type_arg_display_name(key).into_owned()
                            }
                        }
                        _ => {
                            let s = v.to_string_value();
                            s.trim_start_matches('(').trim_end_matches(')').to_string()
                        }
                    })
                    .collect::<Vec<_>>()
                    .join(",");
                if args.is_empty() && name == crate::sym!("Hash") {
                    target.clone()
                } else {
                    let spelled = format!("{}[{}]", name, args);
                    self.types.register_written_parameterized_subclass(&spelled);
                    Value::package(Symbol::intern(&spelled))
                }
            }
            // Pair subscript: $pair<key> returns value if key matches, Nil otherwise
            (ValueView::Pair(key, value), ValueView::Str(idx)) => {
                if key.as_str() == idx.as_str() {
                    value.clone()
                } else {
                    Value::NIL
                }
            }
            (ValueView::ValuePair(key, value), ValueView::Str(idx)) => {
                if key.to_string_value() == ***idx {
                    value.clone()
                } else {
                    Value::NIL
                }
            }
            // An enum-valued key (`$pair{CSSValue::IntegerComponent}` on a `Str`
            // enum) subscripts by its string form, like a Str key.
            // Cost: O(k), k = key length.
            (ValueView::Pair(key, value), ValueView::Enum { .. }) => {
                if *key == index.to_string_value() {
                    value.clone()
                } else {
                    Value::NIL
                }
            }
            (ValueView::ValuePair(key, value), ValueView::Enum { .. }) => {
                if key.to_string_value() == index.to_string_value() {
                    value.clone()
                } else {
                    Value::NIL
                }
            }
            // Any other key of a Pair, by its string form too.
            // Cost: O(k), k = key length.
            (
                ValueView::Pair(..) | ValueView::ValuePair(..),
                ValueView::Int(_)
                | ValueView::Num(_)
                | ValueView::Rat(..)
                | ValueView::Bool(_)
                | ValueView::Mixin(..)
                | ValueView::Instance { .. },
            ) if !is_positional => {
                // `eq` reads the string that a `Str` with a role mixed in, or
                // of a subclass, is; any other object answers its `.Str`.
                let key = if matches!(index.view(), ValueView::Instance { .. })
                    && !index.isa_check("Str")
                {
                    self.stringify_value(index.clone())?
                } else {
                    index.to_string_value()
                };
                match target.view() {
                    ValueView::Pair(held, value) if *held == key => value.clone(),
                    ValueView::ValuePair(held, value) if held.to_string_value() == key => {
                        value.clone()
                    }
                    _ => Value::NIL,
                }
            }
            // Array + Str is only reachable for an ASSOCIATIVE subscript: a
            // positional one numified its index up front, so it never arrives
            // here as a Str. A List or Array does not support associative
            // indexing: rakudo's `Any.AT-KEY` answers a Failure naming the
            // real type (`List`, `Array[Int]`, a subclass), which throws only
            // when sunk (#19892).
            (ValueView::Array(..), ValueView::Str(_)) => self.assoc_indexing_failure_of(&target),
            // An allomorph angle-word subscript (`$ref<0>` — an IntStr Mixin)
            // is still ASSOCIATIVE indexing: the same Failure as the Str-key
            // arm above.
            (ValueView::Array(..), ValueView::Mixin(..)) if !is_positional => {
                self.assoc_indexing_failure_of(&target)
            }
            // Associative indexing on non-hash types returns a Failure
            (_, ValueView::Str(_))
                if matches!(
                    target.view(),
                    ValueView::Int(_)
                        | ValueView::BigInt(_)
                        | ValueView::Num(_)
                        | ValueView::Rat(..)
                        | ValueView::Bool(_)
                ) =>
            {
                let type_name = crate::value::types::what_type_name(&target);
                make_assoc_indexing_failure(&type_name)
            }
            // Scalar value with integer index: treat as single-element list
            (_, ValueView::Int(0))
                if !matches!(
                    target.view(),
                    ValueView::Array(..) | ValueView::Hash(_) | ValueView::Nil
                ) =>
            {
                target.clone()
            }
            (_, ValueView::Int(i))
                if !matches!(target.view(), ValueView::Array(..) | ValueView::Hash(_)) && i > 0 =>
            {
                make_scalar_index_out_of_range_failure(i)
            }
            // Scalar value with WhateverCode index: treat as single-element list
            (_, ValueView::Sub(data))
                if !matches!(
                    target.view(),
                    ValueView::Array(..) | ValueView::Hash(_) | ValueView::Instance { .. }
                ) =>
            {
                let idx = self.call_subscript_code(&data, 1);
                let i = match idx.view() {
                    ValueView::Int(i) => Some(i),
                    ValueView::Num(n) => Some(n as i64),
                    ValueView::Rat(n, d) => {
                        if d != 0 {
                            Some((crate::value::rat_to_f64(n, d)).floor() as i64)
                        } else {
                            None
                        }
                    }
                    _ => None,
                };
                // `$scalar[0 .. *-2]`: the closure yields a Range, which slices
                // the one-element list `($scalar,)`; an empty range is `()`.
                let range_bounds = match idx.view() {
                    ValueView::Range(a, b) => Some((a, b)),
                    ValueView::RangeExcl(a, b) => Some((a, b - 1)),
                    ValueView::RangeExclStart(a, b) => Some((a + 1, b)),
                    ValueView::RangeExclBoth(a, b) => Some((a + 1, b - 1)),
                    _ => None,
                };
                if let Some((lo, hi)) = range_bounds {
                    if lo >= 1 {
                        return Err(RuntimeError::out_of_range("Index", Value::int(lo), "0..0"));
                    }
                    let items = if lo <= 0 && hi >= 0 {
                        vec![target.clone()]
                    } else {
                        Vec::new()
                    };
                    self.stack.push(Value::array(items));
                    return Ok(());
                }
                match i {
                    Some(0) => target.clone(),
                    Some(i) if i < 0 => make_scalar_effective_index_failure(i),
                    _ => Value::NIL,
                }
            }
            // Scalar value with Range index: treat as single-element list.
            // If the range start >= 1, it's out of range (0..0).
            (_, _)
                if !matches!(
                    target.view(),
                    ValueView::Array(..)
                        | ValueView::Hash(_)
                        | ValueView::Nil
                        | ValueView::Instance { .. }
                ) && matches!(
                    index.view(),
                    ValueView::Range(..)
                        | ValueView::RangeExcl(..)
                        | ValueView::RangeExclStart(..)
                        | ValueView::RangeExclBoth(..)
                        | ValueView::GenericRange { .. }
                ) =>
            {
                // Extract the start of the range
                let start = match index.view() {
                    ValueView::Range(a, _)
                    | ValueView::RangeExcl(a, _)
                    | ValueView::RangeExclBoth(a, _) => a,
                    ValueView::RangeExclStart(a, _) => a + 1,
                    ValueView::GenericRange { start, .. } => start.to_f64() as i64,
                    _ => 0,
                };
                if start >= 1 {
                    return Err(RuntimeError::out_of_range(
                        "Index",
                        Value::int(start),
                        "0..0",
                    ));
                }
                target.clone()
            }
            // `*` lists what the value lists: a `Channel`'s values, or the
            // `Promise` itself.
            (ValueView::Channel(_), ValueView::Whatever) if is_positional => {
                self.try_compiled_method_or_interpret(target.clone(), "list", vec![])?
            }
            (ValueView::Promise(_), ValueView::Whatever) if is_positional => {
                Value::array(vec![target.clone()])
            }
            // A slice reads each place, of which only the first is there.
            (ValueView::Channel(_) | ValueView::Promise(_), ValueView::Array(..))
                if is_positional =>
            {
                one_element_positional_read(&target, &index)
            }
            // A type-object index (an uninitialized `my $i;`, or a bare type
            // like `Int`) reached no arm above that gives it meaning: raku's
            // `postcircumfix:<[ ]>` refuses to index with one rather than
            // silently reading `Nil`/`Any`.
            _ if is_positional && crate::vm::vm_var_ops::is_type_object_index(&index) => {
                return Err(self.type_object_index_error(&index, Some(&target), None));
            }
            _ => Value::NIL,
        };
        self.stack.push(result);
        Ok(())
    }
}

/// Create a Failure for "Type X does not support associative indexing."
/// The index that a range among the indices of a slice stands for when it
/// arrives in a container (`@a[$range, 4]`). `None` for any other index.
// Cost: O(1).
fn held_range_index(index: &Value) -> Result<Option<Value>, RuntimeError> {
    let held = index.deref_container();
    match held.view() {
        ValueView::Scalar(inner) if inner.is_range() => {
            Interpreter::itemized_range_index(inner).map(Some)
        }
        _ => Ok(held.is_range().then_some(held)),
    }
}

pub(super) fn make_assoc_indexing_failure(type_name: &str) -> Value {
    RuntimeError::assoc_indexing_failure(&crate::value::user_facing_type_name(type_name))
}

/// Create a Failure wrapping X::OutOfRange for effective negative indices.
pub(super) fn make_out_of_range_failure(effective_index: i64) -> Value {
    RuntimeError::out_of_range_failure("Effective index", Value::int(effective_index), "0..^Inf")
}

/// Create a Failure wrapping X::OutOfRange for indexing a scalar value (a
/// single-element list) past index 0, e.g. `"foo"[2]`. Raku reports
/// `what => "Index"`, `range => "0..0"` and the offending index as `got`.
pub(super) fn make_scalar_index_out_of_range_failure(index: i64) -> Value {
    RuntimeError::out_of_range_failure("Index", Value::int(index), "0..0")
}

/// Create a Failure wrapping X::OutOfRange for a scalar value indexed from the
/// end past its only item, e.g. `5[*-2]`.
pub(super) fn make_scalar_effective_index_failure(index: i64) -> Value {
    RuntimeError::out_of_range_failure("Effective index", Value::int(index), "0..0")
}

/// The first index a Range subscript addresses, without reifying it (the
/// range may be lazy, as in `'foo'[2..*]`).
pub(super) fn range_start_index(index: &Value) -> i64 {
    match index.view() {
        ValueView::Range(a, _) | ValueView::RangeExcl(a, _) => a,
        ValueView::RangeExclStart(a, _) | ValueView::RangeExclBoth(a, _) => a + 1,
        ValueView::GenericRange {
            start, excl_start, ..
        } => start.to_f64() as i64 + i64::from(excl_start),
        _ => 0,
    }
}

/// The half-open `[start, end)` index window an *inclusive* `a..b` subscript
/// addresses over a container of `len` elements, or `None` when the range is
/// empty. An unbounded end (`@a[3..*]`) stops at `len`; a bounded one keeps
/// its own end so an over-long range still pads with the typed default
/// (`@a[0..5]` on a 3-element array is `(1, 2, 3, Any, Any, Any)`).
///
/// Doing this in `i64` matters: `b` can be negative at runtime (`my $e = -1;
/// @a[0 .. $e]`), and casting that end to `usize` first turned `-1` into
/// `usize::MAX`, so the slice loop ran essentially forever instead of
/// answering the empty list raku answers.
///
/// A negative *start* is an error rather than an empty slice, matching raku:
/// `@a[$s .. 2]` with `$s == -1` throws `X::OutOfRange`, the same way a plain
/// `@a[$s]` read does.
fn inclusive_range_window(
    a: i64,
    b: i64,
    len: usize,
) -> Result<Option<(usize, usize)>, RuntimeError> {
    if a < 0 {
        return Err(RuntimeError::out_of_range(
            "Index",
            Value::int(a),
            "0..^Inf",
        ));
    }
    let end_excl = if crate::vm::vm_var_ops::range_end_is_unbounded(b) {
        len as i64
    } else {
        b.saturating_add(1)
    };
    if end_excl <= a {
        return Ok(None);
    }
    Ok(Some((a as usize, end_excl as usize)))
}

/// The `.Int` of a numified subscript: an integer passes through exactly (so
/// a big index keeps its value), anything else truncates toward zero the way
/// `Int()` does — `@a["1.9"]` is `@a[1]`.
pub(super) fn numeric_index_to_int(n: &Value) -> i64 {
    match n.view() {
        ValueView::Int(i) => i,
        _ => n.to_f64().trunc() as i64,
    }
}

/// Whether the range `index` names no place at all of a list of one element.
/// A range that names a place other than 0 is the X::OutOfRange of the first
/// such place, except that an endless range stops at the end of the list.
// Cost: O(1).
pub(crate) fn one_element_range_is_empty(index: &Value) -> Result<bool, RuntimeError> {
    // The half-open window of places; an endless range has no `last`.
    let (first, last) = if crate::builtins::is_infinite_range(index) {
        (range_start_index(index), None)
    } else {
        let (first, last) = match index.view() {
            ValueView::GenericRange {
                start,
                end,
                excl_start,
                excl_end,
            } => generic_range_window(
                generic_range_endpoint_as_f64(start),
                generic_range_endpoint_as_f64(end),
                excl_start,
                excl_end,
            ),
            _ => match range_params(index) {
                Some((start, end, _, excl_end)) => {
                    (start, end.saturating_add(i64::from(!excl_end)))
                }
                None => return Ok(false),
            },
        };
        (first, Some(last))
    };
    let outside = match last {
        Some(last) if last <= first => return Ok(true),
        // `0^..*` starts just past the end of the list.
        None if first == 1 && range_excludes_start(index) => return Ok(true),
        _ if first != 0 => first,
        Some(last) if last > 1 => 1,
        _ => return Ok(false),
    };
    Err(RuntimeError::out_of_range(
        "Index",
        Value::int(outside),
        "0..0",
    ))
}

/// Whether `range` leaves its start out.
// Cost: O(1).
fn range_excludes_start(range: &Value) -> bool {
    match range.view() {
        ValueView::RangeExclStart(..) | ValueView::RangeExclBoth(..) => true,
        ValueView::GenericRange { excl_start, .. } => excl_start,
        _ => false,
    }
}

/// One positional read of a value that does not do `Positional`: it is a
/// one-element list holding itself, so index 0 answers the value (decontainer-
/// ized, as `Any.AT-POS` is) and every other index answers the out-of-range
/// Failure. An index list reads each of its elements this way, so a slice
/// keeps its shape.
pub(super) fn one_element_positional_read(target: &Value, index: &Value) -> Value {
    if let ValueView::Array(indices, ..) = index.view() {
        return Value::array(
            indices
                .iter()
                .map(|i| one_element_positional_read(target, i))
                .collect::<Vec<_>>(),
        );
    }
    let i = match index.view() {
        ValueView::Int(i) => i,
        ValueView::Num(n) => n as i64,
        // A non-numeric index cannot address the single slot; report it as
        // the out-of-range it is rather than silently answering the value.
        _ => return make_scalar_index_out_of_range_failure(1),
    };
    if i == 0 {
        // `Any.AT-POS` hands back the value itself, decontainerized: reading
        // `$c[0]` out of `my $c = {a => 1}` is `{:a(1)}`, not the itemized
        // `${:a(1)}` the `$` holds. A hash carries its itemization as a flag
        // on the value rather than a `Scalar` wrapper, so both axes are
        // stripped. (No `Array` reaches here — it does `Positional`.)
        target.descalarize().clone().with_hash_itemized(false)
    } else {
        make_scalar_index_out_of_range_failure(i)
    }
}

/// Whether `part`, the answer for a nested part of a slice, is an empty list.
// Cost: O(1).
fn names_no_element(part: &Value) -> bool {
    matches!(part.view(), ValueView::Array(items, _) if items.is_empty())
}

/// Normalize a bind-time array-slice index (`@array[1,2]`) to a list of
/// positions. Returns `None` for a single-index value (handled by the
/// existing `index_to_usize` path instead) or an unconvertible index.
fn slice_bind_indices(index: &Value) -> Option<Vec<usize>> {
    let items: &[Value] = index.as_list_items()?;
    items
        .iter()
        .map(crate::vm::vm_var_multidim_helpers::index_to_usize)
        .collect()
}

/// An eigenstate of a Junction between braces as the one key it is: a list, a
/// range or a `*` in it selects no slice, unlike one written there
/// (`%h{any((1, 2), 3)}` asks for the keys "1 2" and "3").
// Cost: O(1).
pub(super) fn one_key(eigenstate: &Value) -> Value {
    let selects_many = matches!(eigenstate.view(), ValueView::Whatever)
        || super::vm_hyper_method_ops::hyper_subscript_index_is_slice(eigenstate);
    if selects_many {
        Value::str(eigenstate.to_string_value())
    } else {
        eigenstate.clone()
    }
}

/// Whether a lazy (bind/container-mode) subscript's run-time index selects
/// more than one element: a slice list, a range, a `Seq`, a `Junction`, a
/// `*`, or a `WhateverCode` in `[...]` (an `Array` target resolves it to one
/// position first). An itemized list `$(1,2)` is a single key.
fn lazy_index_selects_many(index: &Value, is_positional: bool) -> bool {
    match index.view() {
        ValueView::Junction { .. } | ValueView::Whatever => true,
        // Between braces a code object is one key (#24405).
        ValueView::Sub(_) => is_positional,
        _ => super::vm_hyper_method_ops::hyper_subscript_index_is_slice(index),
    }
}

/// Whether a positional subscript calls a `WhateverCode` with the target's
/// element count: the index is one, or a list holding one (`@a[0, *-1]`).
// Cost: O(k), k = elements of a list index.
pub(super) fn index_needs_target_elems(index: &Value) -> bool {
    match index.view() {
        ValueView::Sub(_) => true,
        ValueView::Array(items, _) => items
            .iter()
            .any(|item| matches!(item.view(), ValueView::Sub(_))),
        _ => false,
    }
}

/// The associative twin of [`Interpreter::index_fast_path_element`]:
/// `%h{$k}` for a plain `Str` or `Int` key that is PRESENT in a hash with
/// no object-hash key type ([`crate::value::HashData::plain_key_read`],
/// which a cell snapshot's key read shares).
#[inline]
// Cost: O(1) expected (one hash probe; an `Int` key is formatted in O(d),
// d <= 20 digits).
pub(super) fn hash_fast_path_element(target: &Value, index: &Value) -> Option<Value> {
    let ValueView::Hash(items) = target.view() else {
        return None;
    };
    super::vm_decimal_key::with_plain_key_text(index, |key| {
        // Another thread can be inserting into (and rehashing) the table
        // or refilling it in place, which rewrites every field of the
        // node; read under its stripe, the key-type test included, as the
        // positional twin does (ADR-0068, #18651, #18667). One relaxed
        // load until a second mutator thread exists.
        let _structure = if crate::value::container_lock::multi_mutator_threads_live() {
            crate::value::container_lock::ContainerStructGuard::acquire_for(None, target)
        } else {
            None
        };
        items.plain_key_read(key)
    })
}

/// Whether the lazy `list` is known to end: one marked `.lazy` over elements
/// it has, or stages over a finite source (`(1..4).lazy.kv`).
// Cost: O(p), p = pipe stages of the list.
fn ends_when_read(list: &crate::value::LazyList) -> bool {
    !list.is_lazy_infinite()
        && !list.draws_on_open_source()
        && (list.lazy_pipe.is_some() || list.is_cache_only())
}

/// How many leading elements a subscript into a not-yet-reified `Seq`
/// needs, when that can be determined without reading the source itself
/// (an Int index, a bounded Range, or a slice — `@a[6, 8..11]` — built
/// from those). `None` means "can't bound it statically" (an unbounded
/// Range, a Whatever, an object subscript, ...), so the caller must fall
/// back to a full reify. Used only by the `IoLines`-source bounded-read
/// special case (`reify_seq_body_prefix`) — see the call site.
pub(super) fn seq_subscript_needed_count(index: &Value) -> Option<usize> {
    match index.view() {
        ValueView::Int(i) if i >= 0 => Some((i as usize).saturating_add(1)),
        // Positional subscripts numify Rat/FatRat values by truncating
        // toward zero. Recognizing those here is important for a deferred
        // Seq: otherwise an integral Rat index makes the caller reify an
        // unbounded source instead of pulling its finite prefix.
        ValueView::Rat(n, d) if d != 0 => n
            .checked_div(d)
            .filter(|i| *i >= 0)
            .map(|i| (i as usize).saturating_add(1)),
        ValueView::FatRat(n, d) if d != 0 => n
            .checked_div(d)
            .filter(|i| *i >= 0)
            .map(|i| (i as usize).saturating_add(1)),
        _ if index.is_range() => crate::vm::vm_helpers_lazy::index_list_needed(index),
        ValueView::Array(items, _) => {
            let mut max = 0usize;
            for item in items.iter() {
                max = max.max(seq_subscript_needed_count(item)?);
            }
            Some(max)
        }
        ValueView::Slip(items) => {
            let mut max = 0usize;
            for item in items.iter() {
                max = max.max(seq_subscript_needed_count(item)?);
            }
            Some(max)
        }
        _ => None,
    }
}

/// The exact `i64` an endpoint represents, or `None` when no such value
/// exists — either because the endpoint isn't a whole number (a fractional
/// `Num`/`Rat` range steps by `.succ`, not `start + i`) or because it is a
/// whole number too large/small to fit `i64` (an IPv6-scale `BigInt`, or a
/// non-finite `Num`). Both cases must fall back to the `value_to_list` path
/// in `range_params`'s caller rather than silently truncating.
fn endpoint_as_exact_i64(v: &Value) -> Option<i64> {
    use num_traits::ToPrimitive;
    match v.view() {
        ValueView::Int(i) => Some(i),
        ValueView::BigInt(n) => n.to_i64(),
        ValueView::Num(f) => {
            if f.is_finite() && f.fract() == 0.0 {
                if f >= i64::MIN as f64 && f <= i64::MAX as f64 {
                    Some(f as i64)
                } else {
                    None
                }
            } else {
                None
            }
        }
        ValueView::Rat(n, 1) => Some(n),
        ValueView::FatRat(n, 1) => Some(n),
        ValueView::Enum { value, .. } => value.as_index_i64(),
        _ => None,
    }
}

/// A `GenericRange` endpoint's numeric value, or `0.0` for anything
/// non-numeric (`Whatever`/WhateverCode are resolved by the caller before
/// this runs). Dividing two `Int`s in Raku always produces a `Rat`, even on
/// an even split (`2/2` is `Rat` `1.0`, not `Int` `1`), so a `Rat`/`FatRat`
/// endpoint here is the common case a positional subscript hits, not an edge
/// case — `^($x.codes / 2)` in Email::Simple's header-folding preprocessor is
/// exactly this shape.
pub(super) fn generic_range_endpoint_as_f64(val: &Value) -> f64 {
    match val.view() {
        ValueView::Int(i) => i as f64,
        ValueView::Num(f) => f,
        ValueView::Rat(n, d) | ValueView::FatRat(n, d) if d != 0 => crate::value::rat_to_f64(n, d),
        ValueView::Enum { .. } => val.range_endpoint().to_f64(),
        ValueView::Bool(flag) => f64::from(u8::from(flag)),
        _ => 0.0,
    }
}

/// The half-open `[first, last)` index window an already-evaluated numeric
/// `GenericRange` subscript addresses. The range steps by one from its start
/// (from `start + 1` when that is excluded) while it stays in bounds, and each
/// step is truncated to an index, as rakudo does: `@a[1.5..3]` reads 1.5 and
/// 2.5, so indices 1 and 2, and `@a[^2.5]` reads 0, 1 and 2. A whole `Rat`
/// (`2/2`) behaves like the equal `Int`.
///
/// An infinite `end` saturates to `i64::MAX`; the caller clamps it to the
/// container's length.
// Cost: O(1).
pub(super) fn generic_range_window(
    start: f64,
    end: f64,
    excl_start: bool,
    excl_end: bool,
) -> (i64, i64) {
    let start = if excl_start { start + 1.0 } else { start };
    let first = start.trunc() as i64;
    let span = end - start;
    if span < 0.0 || span.is_nan() {
        return (first, first);
    }
    let steps = span.floor() as i64;
    let steps = if excl_end && span.fract() == 0.0 {
        steps
    } else {
        steps.saturating_add(1)
    };
    (first, first.saturating_add(steps))
}

/// The last element an integer `range` ending at `end` may reach, `None` for
/// an open end: its elements go on past `i64` as big integers.
// Cost: O(1).
pub(super) fn int_range_last(range: &Value, end: i64, excl_end: bool) -> Option<i128> {
    let open = end == i64::MAX && crate::builtins::is_infinite_range(range);
    (!open).then(|| i128::from(end) - i128::from(excl_end))
}

/// Element `i` of `range`, whose whole-number elements go from `start` to
/// `last` ([`int_range_last`]), `Nil` when it has none. The elements have the
/// type of the range's start: `(1e0..3e0)[0]` is a Num.
// Cost: O(1).
pub(super) fn int_range_element(range: &Value, start: i64, last: Option<i128>, i: i64) -> Value {
    let val = i128::from(start) + i128::from(i);
    if i < 0 || last.is_some_and(|last| val > last) {
        return Value::NIL;
    }
    let Ok(small) = i64::try_from(val) else {
        return Value::from_bigint(num_bigint::BigInt::from(val));
    };
    if let ValueView::GenericRange { start, .. } = range.view() {
        match start.view() {
            ValueView::Num(_) => return Value::num(small as f64),
            ValueView::Rat(..) => return Value::rat_raw(small, 1),
            ValueView::FatRat(..) => return Value::fat_rat_raw(small, 1),
            _ => {}
        }
    }
    Value::int(small)
}

/// The first integer a Range names, whatever its end is.
// Cost: O(1).
fn range_first_position(range: &Value) -> Option<i64> {
    match range.view() {
        ValueView::Range(a, _) | ValueView::RangeExcl(a, _) => Some(a),
        ValueView::RangeExclStart(a, _) | ValueView::RangeExclBoth(a, _) => Some(a + 1),
        ValueView::GenericRange {
            start, excl_start, ..
        } => endpoint_as_exact_i64(start)?.checked_add(i64::from(excl_start)),
        _ => None,
    }
}

/// Extract (start, end, excl_start, excl_end) from a Range value.
pub(super) fn range_params(v: &Value) -> Option<(i64, i64, bool, bool)> {
    match v.view() {
        ValueView::Range(a, b) => Some((a, b, false, false)),
        ValueView::RangeExcl(a, b) => Some((a, b, false, true)),
        ValueView::RangeExclStart(a, b) => Some((a + 1, b, true, false)),
        ValueView::RangeExclBoth(a, b) => Some((a + 1, b, true, true)),
        ValueView::GenericRange {
            start,
            end,
            excl_start,
            excl_end,
        } => {
            let s = endpoint_as_exact_i64(start)?;
            let e = endpoint_as_exact_i64(end)?;
            let s = if excl_start { s.checked_add(1)? } else { s };
            Some((s, e, excl_start, excl_end))
        }
        _ => None,
    }
}

/// Recursively collect every leaf element of a (possibly deeply nested)
/// array into `out`, in depth-first order. Used by the HyperWhatever (`**`)
/// hammer index `@a[**]`, which flattens all nested arrays to a single flat
/// list of leaves.
pub(super) fn hyperwhatever_hammer_collect(items: &[Value], out: &mut Vec<Value>) {
    for item in items {
        match item.view() {
            ValueView::Array(data, _) => {
                hyperwhatever_hammer_collect(data.items(), out);
            }
            _ => out.push(item.clone()),
        }
    }
}

/// When indexing an array with a multi-index list (e.g. `@a[0..2, 0..2]`),
/// check if an individual index element is a Range and, if so, resolve it
/// to a sublist (slice). Returns `None` if the index is not a range.
pub(super) fn resolve_range_index_slice(
    idx: &Value,
    items: &crate::gc::Gc<crate::value::ArrayData>,
    kind: crate::value::ArrayKind,
    _len: i64,
    vm: &mut Interpreter,
) -> Option<Vec<Value>> {
    let (start, end, excl_end) = match idx.view() {
        ValueView::Range(a, b) => (a, b, false),
        ValueView::RangeExcl(a, b) => (a, b, true),
        ValueView::RangeExclStart(a, b) => (a + 1, b, false),
        ValueView::RangeExclBoth(a, b) => (a + 1, b, true),
        ValueView::GenericRange {
            start,
            end,
            excl_start,
            excl_end,
        } => {
            let s = start.to_f64() as i64 + if excl_start { 1 } else { 0 };
            let e = end.to_f64() as i64;
            (s, e, excl_end)
        }
        _ => return None,
    };
    let start = start.max(0) as usize;
    // An unbounded end (`@a[3..*]`) clamps to the array length; a bounded
    // end reads out-of-bounds indices as the typed default (Any), mirroring
    // the standalone `@a[8..11]` slice path (so `@a[6, 8..11]` on a short or
    // empty array yields Anys, not a truncated empty sublist).
    let actual_end = if crate::vm::vm_var_ops::range_end_is_unbounded(end) {
        items.len()
    } else {
        let e = if excl_end { end } else { end.saturating_add(1) };
        e.max(0) as usize
    };
    let default = vm.typed_container_default(&Value::array_with_kind(
        crate::value::Value::array_arc(items.clone().to_vec()),
        kind,
    ));
    let mut result = Vec::new();
    for i in start..actual_end {
        result.push(vm.resolve_array_entry(items, kind, i, default.clone()));
    }
    Some(result)
}

impl crate::runtime::dispatch_state::DispatchState {
    /// Whether a `postcircumfix:<[ ]>` family is lexically imported here (a
    /// `LexImportBuiltinOp` scope is active), so an Array receiver may be
    /// subscripted by one of its candidates rather than natively.
    // Cost: O(s), s = active lexical operator scopes.
    pub(super) fn lexical_postcircumfix_in_scope(&self) -> bool {
        let op_name = crate::symbol::Symbol::intern(
            crate::lexical_builtin_op::postcircumfix_of_subscript(true),
        );
        self.lexical_operator_scopes
            .iter()
            .any(|scope| scope.name == op_name)
    }
}

/// The symbols Map of a `Stash` / `PseudoStash` value, or `None` for any
/// other value.
// Cost: O(1).
fn stash_symbols(target: &Value) -> Option<Value> {
    let ValueView::Instance {
        class_name,
        attributes,
        ..
    } = target.view()
    else {
        return None;
    };
    if !crate::value::types::is_stash_class_name(class_name.as_str()) {
        return None;
    }
    attributes.as_map().get("symbols").cloned()
}

/// Whether `index` is a Range from a negative position, which a slice refuses.
// Cost: O(1).
fn starts_below_zero(index: &Value) -> bool {
    match index.view() {
        ValueView::Range(from, to) | ValueView::RangeExcl(from, to) => from < 0 && from <= to,
        _ => false,
    }
}

/// Whether `item`, stored in a List, is a value with no elements of its own
/// and no container around it.
// Cost: O(1).
fn is_bare_item(item: &Value) -> bool {
    !item.is_container_ref()
        && !item.is_proxy_value()
        && item.is_one_element_under_positional_subscript()
        && crate::runtime::types::value_is_defined(item)
}
