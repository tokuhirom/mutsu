//! ADR-0067's subscript-receiver producer: `@a[0].mut` and `%h<a>.mut` hand the
//! element's own container to a callee that binds its invocant raw.
//!
//! Slice 3b made the *arrival* direction work by boxing the receiver's storage
//! location and arming a one-slot channel the parameter binder consumes. It
//! could only do that for a receiver the call site can **name**: `CallMethodMut`
//! carries a `target_name_idx`, and `capture_lvalue_invocant_cell` turns that
//! name into a location. A subscript receiver has neither half —
//! `--dump-bytecode` on `@a[0].mut` is
//!
//! ```text
//! GetArrayVar(0); LoadConst(3); Index { is_positional: true }; CallMethod { .. }
//! ```
//!
//! a plain `CallMethod` with no name, whose receiver is the *value* the `Index`
//! op already read out of the array. There is nothing left to box.
//!
//! So this is a **producer**, not another consumer: [`OpCode::IndexInvocantRef`]
//! hands over the element's own `Scalar` cell rather than its value, and the
//! rest of the machinery is reused verbatim —
//!
//! - `CallMethod`'s existing decontainerize chokepoint (`exec_call_method_op_impl`,
//!   "a method invocant that is a first-class element container ... is
//!   transparent to method dispatch") already makes a `ContainerRef` receiver
//!   invisible to every callee, so no new guard is needed to keep the ~40
//!   `Instance`/`Array`/`Hash` branches from seeing one;
//! - slice 3b's [`Interpreter::arm_raw_invocant_arrival`] already prefers an
//!   existing `ContainerRef` receiver over minting a cell, so it consumes what
//!   this produces with no new transport.
//!
//! **Why the emission can be unconditional and the gate cannot be the
//! compiler's.** Rawness depends on the element's runtime type (and, for the
//! dynamic spelling, on a runtime method-name string), so every
//! `<subscript>.method(...)` compiles to this op. What keeps that affordable is
//! the same set-only process-global mirror slice 3b gates on: with no
//! raw-invocant method declared anywhere in the program, the op is one relaxed
//! atomic load followed by the ordinary `Index` implementation, byte for byte.

use super::*;

/// The positions an endless Range subscript selects from `len` elements: it
/// stops at the end of the array (`@a[1..*]`), where a finite one also selects
/// the positions past it (`@a[0..99]`). `None` for anything that is not an
/// endless Range of integers from 0 up.
// Cost: O(1).
pub(super) fn endless_range_in_reach(index: &Value, len: usize) -> Option<std::ops::Range<i64>> {
    let from = match index.view() {
        ValueView::Range(from, i64::MAX) | ValueView::RangeExcl(from, i64::MAX) => from,
        ValueView::RangeExclStart(from, i64::MAX) | ValueView::RangeExclBoth(from, i64::MAX) => {
            from.checked_add(1)?
        }
        ValueView::GenericRange {
            start, excl_start, ..
        } if crate::value::flat::is_infinite_range(index) => match start.view() {
            ValueView::Int(from) => from.checked_add(i64::from(excl_start))?,
            _ => return None,
        },
        _ => return None,
    };
    let to = i64::try_from(len).ok()?;
    (from >= 0).then_some(from..to)
}

/// Whether a subscript of `index` may select several elements.
// Cost: O(1).
pub(super) fn selects_a_slice(index: &Value) -> bool {
    matches!(
        index.view(),
        ValueView::Array(..)
            | ValueView::Range(..)
            | ValueView::RangeExcl(..)
            | ValueView::RangeExclStart(..)
            | ValueView::RangeExclBoth(..)
            | ValueView::GenericRange { .. }
            | ValueView::Sub(_)
    )
}

/// Whether a slice of `target` by `index` is a new native array, whose elements
/// are its own. Only a list of literal numbers (`@a[0, 1]`) selects the
/// elements of a native array one by one, as in rakudo.
// Cost: O(k), k = indices written in the subscript.
pub(super) fn copies_native_slice(target: &Value, index: &Value) -> bool {
    if !selects_a_slice(index) || !crate::builtins::method_table::is_native_array(target) {
        return false;
    }
    match index.view() {
        ValueView::Array(items, kind) => {
            !kind.is_immutable_list()
                || !items.iter().all(|i| matches!(i.view(), ValueView::Int(_)))
        }
        _ => true,
    }
}

/// The number of elements of `items`, which `array` holds, while no other
/// thread restructures it (ADR-0068).
// Cost: O(1).
fn length_under_lock(array: &Value, items: &crate::value::ArrayData) -> usize {
    let _structure = crate::value::container_lock::ContainerStructGuard::acquire_for(None, array);
    items.len()
}

impl Interpreter {
    /// `Index` in receiver position. Produces the element's container when the
    /// program could have a raw-invocant callee, and is `Index` otherwise.
    pub(crate) fn exec_index_invocant_ref_op(
        &mut self,
        is_positional: bool,
        vivify: bool,
        slice_cells: bool,
        want_cell: bool,
    ) -> Result<(), RuntimeError> {
        if is_positional && slice_cells && !vivify && self.take_plain_list_span() {
            return Ok(());
        }
        if is_positional && vivify {
            self.positional_store_index_on_top(None)?;
            self.refuse_container_outside_shape()?;
        }
        if !is_positional && vivify {
            // `%h{*}.push(7)`: the slice, which is a List, not an element.
            if self
                .stack
                .last()
                .is_some_and(|key| matches!(key.view(), ValueView::Whatever))
                && let Some(at) = self.stack.len().checked_sub(2)
                && self.stack[at].with_deref(|held| held.descalarize().as_hash().is_some())
            {
                self.stack.pop();
                let hash = self.stack.pop().unwrap_or(Value::NIL).into_deref();
                let elements = match hash.descalarize().view() {
                    ValueView::Hash(map) => map.values().map(Value::deref_container).collect(),
                    _ => Vec::new(),
                };
                self.stack.push(Value::array(elements));
                return Ok(());
            }
            self.store_key_on_top()?;
            // `$array<z>.push(1)`: an Array has no keys.
            if let Some(at) = self.stack.len().checked_sub(2)
                && self.stack[at]
                    .with_deref(|held| matches!(held.descalarize().view(), ValueView::Array(..)))
            {
                let held = self.stack[at].deref_container();
                if let Some(refusal) =
                    self.scalar_subscript_protocol_error(held.descalarize(), false)
                {
                    return Err(refusal);
                }
            }
        }
        // `$p[1].push(3)` on an empty `Proxy` stores the Array it indexes.
        if vivify
            && let Some(at) = self.stack.len().checked_sub(2)
            && self.stack[at].with_deref(Value::is_proxy_value)
        {
            let proxy = self.stack[at].deref_container();
            self.stack[at] = self.vivify_proxy(&proxy, is_positional)?;
        }
        // A Junction key threads the whole load over its values: every addressed
        // element is vivified to an `Array` and the call autothreads over a
        // Junction of the stored shared nodes (`%h{ any 0, 1 }.push: 42`).
        let junction_key = if vivify && self.stack.len() >= 2 {
            self.stack.last().cloned()
        } else {
            None
        };
        if let Some(key) = &junction_key
            && let ValueView::Junction { kind, values } = key.view()
        {
            self.stack.pop();
            let container = self.stack.pop().unwrap_or(Value::NIL);
            let mut elems = Vec::with_capacity(values.len());
            for v in values.iter() {
                self.stack.push(container.clone());
                self.stack.push(v.clone());
                self.exec_index_invocant_ref_op(is_positional, true, false, false)?;
                let element = self.stack.pop().unwrap_or(Value::NIL);
                elems.push(self.vivify_element_array(element)?);
            }
            self.stack.push(Value::junction(kind, elems));
            return Ok(());
        }
        if vivify && !is_positional {
            self.hash_key_on_top_through_str()?;
            if let [.., target, index] = self.stack.as_slice()
                && target.with_deref(|held| {
                    matches!(held.descalarize().view(), ValueView::Hash(map) if map.key_type.is_some())
                })
            {
                let (target, index) = (target.clone(), index.clone());
                if target
                    .with_deref(crate::value::shaped_hash::shaped_hash_dims)
                    .is_none()
                {
                    let index = self.coerced_hash_index(&target, index)?;
                    self.validate_object_hash_index(&target, &index)?;
                    if let Some(top) = self.stack.last_mut() {
                        *top = index;
                    }
                }
            }
        }
        // A vivifying method name takes the element's location even when it is
        // missing (the deferred token), so `CallMethod` can store a fresh
        // container into it; any other receiver only needs an existing cell,
        // and only when a raw-invocant callee could bind it.
        // A receiver chain compiled in container mode hands this op a location
        // rather than a container: a deferred token, an empty scalar cell, or an
        // undefined value. The deferred-walk subscript extends the path to the
        // element (creating nothing yet), as a `:=` bind to it would.
        if vivify
            && self.stack.len() >= 2
            && let Some(target) = self.stack.get(self.stack.len() - 2)
            && vivify_target_is_location(target)
        {
            let (target, index) = (target.clone(), self.stack.last().cloned());
            self.vivify_typed_cell(&target, is_positional, index.as_ref())?;
            self.exec_index_autovivify_lazy_op(false, is_positional)?;
            if let Some(location) = self.stack.last().cloned() {
                self.vivify_typed_hole(&location)?;
            }
            return Ok(());
        }
        if (vivify || want_cell || crate::runtime::raw_invocant::any_raw_invocant_method_possible())
            && let Some(cell) = self.take_subscript_element_cell(is_positional, vivify)
        {
            if vivify {
                self.vivify_typed_hole(&cell)?;
            }
            // `skip_postcircumfix_overload` is scoped to ONE subscript dispatch
            // and is consumed by `exec_index_op_with_positional`; consume it
            // here too so producing a cell instead cannot leak the suppression
            // onto the next, unrelated subscript. (An overload can only be
            // declared for an `Instance` receiver, which the producer declines,
            // so this is hygiene rather than a reachable bug today.)
            self.dispatch.skip_postcircumfix_overload = false;
            self.stack.push(cell);
            return Ok(());
        }
        self.seq_subscript_on_top()?;
        // A slice receiver of a method that hands out its elements is the
        // `List` of the selected elements' own cells (#17401).
        if slice_cells && let Some(cells) = self.take_slice_cells(is_positional, false)? {
            self.dispatch.skip_postcircumfix_overload = false;
            self.stack.push(cells);
            return Ok(());
        }
        if !slice_cells
            && is_positional
            && !self.dispatch.lexical_postcircumfix_in_scope()
            && let Some(values) = self.take_whatever_slice_values()
        {
            self.dispatch.skip_postcircumfix_overload = false;
            self.stack.push(values);
            return Ok(());
        }
        self.exec_index_op_with_positional(is_positional)?;
        self.hllize_vm_collection_on_top();
        Ok(())
    }

    /// An element of a typed container (`my Array of Int @x`, whose cells
    /// enforce `Array[Int]`) must be a container of that type: a hole is
    /// vivified to one (a plain `Array` store would lose the element type),
    /// and a defined element is tagged with it, so the method grows it through
    /// its own type check.
    // Cost: O(1) for an untyped or non-container element; a cell store for a
    // typed hole.
    fn vivify_typed_hole(&mut self, cell: &Value) -> Result<(), RuntimeError> {
        let constraint = match cell.view() {
            ValueView::ContainerRef(c) => crate::value::lookup_cell_constraint(&c).map(|c| c.ty),
            ValueView::HashEntryRef { .. } => cell
                .hash_entry_locate()
                .and_then(|t| t.element_constraint())
                .map(|(ty, _)| ty),
            _ => None,
        };
        let Some(ty) = constraint else {
            return Ok(());
        };
        if !ty.starts_with("Array[") && !ty.starts_with("Hash[") {
            return Ok(());
        }
        let current = cell.deref_container();
        match current.descalarize().view() {
            ValueView::Array(..) | ValueView::Hash(..) => {
                Self::tag_element_value_type_in_place(current.descalarize(), &ty);
            }
            ValueView::Nil | ValueView::Package(_) => {
                let fresh = if ty.starts_with("Array[") {
                    Value::real_array(Vec::new())
                } else {
                    Value::hash(crate::value::ValueMap::default())
                };
                Self::tag_element_value_type_in_place(&fresh, &ty);
                if let Some(stored) = self.assign_lvalue_container(cell, fresh) {
                    stored?;
                }
            }
            _ => {}
        }
        Ok(())
    }

    /// An element location produced for a Junction-threaded vivifying call:
    /// an undefined element is replaced by a fresh `Array` stored through the
    /// location, and the element's container node is answered.
    // Cost: O(1) for a cell store.
    pub(super) fn vivify_element_array(&mut self, element: Value) -> Result<Value, RuntimeError> {
        if !element.is_container_ref() && !matches!(element.view(), ValueView::HashEntryRef { .. })
        {
            return Ok(element);
        }
        let current = element.deref_container();
        let undefined = matches!(current.view(), ValueView::Nil)
            || matches!(current.view(), ValueView::Package(p) if p == crate::sym!("Any") || p == crate::sym!("Mu"));
        if !undefined {
            return Ok(current);
        }
        let fresh = Value::real_array(Vec::new());
        if let Some(stored) = self.assign_lvalue_container(&element, fresh.clone()) {
            stored?;
        }
        Ok(fresh)
    }

    /// A raw `VMArray`/`VMHash` element read through a Raku subscript comes
    /// back hllized, as Rakudo's `AT-POS`/`AT-KEY` hand it over (ADR-12666).
    // Cost: O(1) (one tag probe).
    #[inline]
    pub(crate) fn hllize_vm_collection_on_top(&mut self) {
        if let Some(raw) = self.stack.pop_if(|top| top.is_vm_collection()) {
            self.stack.push(raw.hllize_vm_collection());
        }
    }

    /// Whether the subscript on top of the stack names a symbol its 6.e
    /// pseudo-package does not hold: reading it is a Failure, and there is no
    /// element to refer to.
    // Cost: O(1), one hash lookup.
    fn missing_symbol_on_top(&self) -> bool {
        let [.., target, key] = self.stack.as_slice() else {
            return false;
        };
        let (ValueView::Hash(items), ValueView::Str(key)) = (target.view(), key.view()) else {
            return false;
        };
        items.pseudo_stash_6e && !items.contains_key(key.as_str())
    }

    /// `Index` in ARGUMENT position ([`OpCode::IndexArgRef`]). Produces the
    /// element's container when the callee this argument is being compiled for
    /// binds it to the caller's location, and is `Index` otherwise.
    ///
    /// The producer is the same one the receiver half uses, so `$b(@a[0])` and
    /// `@a[0].mut` promote the same slot to the same cell; only the gate
    /// differs, because rawness here is a property of the *callee's signature*
    /// (or of its bare-block-ness) rather than of the element's type.
    pub(crate) fn exec_index_arg_ref_op(
        &mut self,
        code: &CompiledCode,
        mark: &crate::opcode::IndexArgRefMark,
        site: (usize, &CompiledFns),
    ) -> Result<(), RuntimeError> {
        if mark.is_positional
            && let Some(index) = self.stack.pop()
        {
            let index = self.itemized_as_single_subscript(index, true)?;
            self.stack.push(index);
        }
        self.fetch_proxied_aggregate(1)?;
        self.seq_subscript_on_top()?;
        if !mark.is_positional {
            self.aggregate_key_on_top();
        }
        // An inner element that does not exist, or an attribute that holds
        // nothing, was read as `Any`: its location is found by reading the
        // path again.
        let missing_path = self
            .stack
            .len()
            .checked_sub(2)
            .is_some_and(|at| matches!(self.stack[at].view(), ValueView::Package(_)));
        if missing_path
            && self.index_arg_callee_binds_container(code, mark)
            && self.locate_missing_path(code, site.0, site.1)?
        {
            return self.exec_index_autovivify_lazy_op_raw_list_elem(
                true,
                mark.is_positional,
                true,
            );
        }
        // `f($x<a>)` while `$x` still holds `Any`: a parameter that binds the
        // element's container creates it, and `$x`'s, on its first write.
        // So does one of an element that does not exist yet (`f(%h<x>)` whose
        // `$x is rw` goes on to `f($x<a>)`).
        let undefined_root = self.stack.len().checked_sub(2).is_some_and(|at| {
            let root = &self.stack[at];
            super::vm_given_topic_alias::holds_undefined_container(root)
        });
        // `f(@a.map({ $_ })[0])`: the item a Seq holds may be a container.
        let seq_root = self.stack.len() >= 2
            && matches!(
                self.stack[self.stack.len() - 2].view(),
                ValueView::Seq(_) | ValueView::LazyList(_)
            );
        // `f($x[0])` of one item: a parameter that binds a container gets `$x`'s.
        let one_item_root = self.stack.len() >= 2 && {
            let root = self.stack[self.stack.len() - 2].clone();
            self.is_one_item_container(Some(&root))
        };
        if (undefined_root || seq_root || one_item_root)
            && self.index_arg_callee_binds_container(code, mark)
        {
            return self.exec_index_autovivify_lazy_op_raw_list_elem(
                true,
                mark.is_positional,
                true,
            );
        }
        // The index itself may have given the variable its value since its
        // container was read (`f($x[($x = [1, 2]).elems])`).
        if let Some(at) = self.stack.len().checked_sub(2)
            && self.stack[at].is_container_ref()
        {
            self.stack[at] = self.stack[at].deref_container();
        }
        let binds =
            !self.missing_symbol_on_top() && self.index_arg_callee_binds_container(code, mark);
        if binds && !mark.is_positional {
            self.hash_key_on_top_through_str()?;
        }
        if binds && mark.is_positional {
            self.refuse_container_outside_shape()?;
        }
        // The elements of an Array or Hash with roles mixed in are its own.
        if binds
            && let Some(at) = self.stack.len().checked_sub(2)
            && let protocol = if mark.is_positional {
                "AT-POS"
            } else {
                "AT-KEY"
            }
            && let target = self.stack[at].clone()
            && let Some(storage) =
                self.storage_behind_subscript(&target, mark.is_positional, protocol)
        {
            self.stack[at] = storage;
        }
        if binds
            && let Some(cell) = match self.take_subscript_element_cell(mark.is_positional, true) {
                Some(cell) => Some(cell),
                None => self
                    .take_slice_cells(mark.is_positional, true)?
                    .or_else(|| self.take_element_reference(mark.is_positional)),
            }
        {
            // Scoped to ONE subscript dispatch; consume it here too so producing
            // a cell instead cannot leak the suppression onto the next one.
            self.dispatch.skip_postcircumfix_overload = false;
            self.stack.push(cell);
            return Ok(());
        }
        if self.stack.last().is_some_and(selects_a_slice)
            && self.index_arg_callee_writes_elements(code, mark)
            && let Some(slice) = self.take_slice_cells(mark.is_positional, true)?
        {
            self.dispatch.skip_postcircumfix_overload = false;
            self.stack.push(slice);
            return Ok(());
        }
        // A List item that is the cell of a native variable stays a container
        // argument whatever the callee binds, so a multi dispatch sees the
        // `byte` of `($b, $b)[0]` as rakudo does; any other element is read as
        // a value (ADR-15309).
        if mark.is_positional
            && let Some(cell) = self.list_native_item_cell()
        {
            self.stack.pop();
            self.stack.pop();
            self.stack.push(cell);
            return Ok(());
        }
        // A `Buf` element passed to a routine with a native parameter at that
        // position is a native `uint*` container for dispatch, as in rakudo
        // (`m($buf[0])` picks `multi m(byte)`; a `Blob` element stays `Int`):
        // the value is read as usual and boxed in a native-typed cell.
        let buf_native = if mark.is_positional {
            self.buf_item_native_type(code, mark)
        } else {
            None
        };
        // A callee that does not bind the container reads the value, exactly
        // as the plain `Index` op does.
        self.exec_index_op_with_positional(mark.is_positional)?;
        self.decont_native_pos_ref_on_top()?;
        if let Some(native) = buf_native
            && let Some(top) = self.stack.last()
        {
            let native_cell = |value: Value| {
                let cell = crate::gc::Gc::new(crate::value::ContainerCell::new(value));
                crate::value::register_container_constraint(&cell, native);
                Value::container_ref(cell)
            };
            match top.view() {
                ValueView::Int(_) => {
                    let value = self.stack.pop().unwrap_or(Value::NIL);
                    self.stack.push(native_cell(value));
                }
                // A slice (`$buf[2..5]`) is a List of the selected elements,
                // each a native container (#15858): the callee's `@a[0]` then
                // hands the cell on, as for a List literal of native variables.
                ValueView::Array(items, crate::value::ArrayKind::List)
                    if items.iter().all(|v| matches!(v.view(), ValueView::Int(_))) =>
                {
                    let cells: Vec<Value> = items.iter().cloned().map(native_cell).collect();
                    self.stack.pop();
                    self.stack.push(Value::array(cells));
                }
                _ => {}
            }
        }
        Ok(())
    }

    /// The native element type of the `Buf` the subscript on top of the stack
    /// reads (`uint8` for a `buf8`), when the callee has a native-typed
    /// parameter at this argument's position; `None` otherwise, and for a `Blob`
    /// (whose elements rakudo dispatches as boxed `Int`).
    // Cost: O(1) for a non-Buf receiver (one tag probe); a Buf receiver walks
    // the callee's candidates once.
    fn buf_item_native_type(
        &mut self,
        code: &CompiledCode,
        mark: &crate::opcode::IndexArgRefMark,
    ) -> Option<&'static str> {
        let n = self.stack.len();
        let target = self.stack.get(n.checked_sub(2)?)?;
        let ValueView::Instance { class_name, .. } = target.view() else {
            return None;
        };
        let name = class_name.resolve();
        let native = match name.as_str() {
            "buf8" | "Buf[uint8]" | "Buf[byte]" => "uint8",
            "buf16" | "Buf[uint16]" => "uint16",
            "buf32" | "Buf[uint32]" => "uint32",
            "buf64" | "Buf[uint64]" => "uint64",
            _ => return None,
        };
        let crate::opcode::RwArgCallee::Named { name_idx } = &mark.mark.callee else {
            return None;
        };
        let routine = crate::vm::vm_value_helpers::const_str(code, *name_idx);
        let routine_sym = code.const_sym(*name_idx);
        let positional = mark.mark.positional as usize;
        self.routine_takes_native_at(routine, routine_sym, positional)
            .then_some(native)
    }

    /// The cell a `List` (or a scalar holding one) already stores at the
    /// integer index on top of the stack, when that cell is native-typed;
    /// `None` for every other shape. Never promotes a slot: an `Array`'s slots
    /// are fresh `Scalar`s, which rakudo does not dispatch as native.
    /// Leaves the stack alone.
    // Cost: O(1): two tag probes and one slot read.
    fn list_native_item_cell(&self) -> Option<Value> {
        let n = self.stack.len();
        if n < 2 {
            return None;
        }
        let ValueView::Int(i) = self.stack[n - 1].view() else {
            return None;
        };
        let i = usize::try_from(i).ok()?;
        let target = &self.stack[n - 2];
        let held;
        let target = if target.is_container_ref() {
            held = target.deref_container();
            &held
        } else {
            target
        };
        let ValueView::Array(
            items,
            crate::value::ArrayKind::List | crate::value::ArrayKind::ItemList,
        ) = target.view()
        else {
            return None;
        };
        let slot = items.get(i)?;
        slot.native_container_type().is_some().then(|| slot.clone())
    }

    /// `$native-array[$i]` answers the element's reference (`IntPosRef`, what
    /// upstream's typed `CArray` returns from `AT-POS ... is raw`). A plain
    /// read wants the value in it: a number handed to `^`, `x`, `..`, a
    /// subscript or `-` is read by pure Rust that cannot FETCH. The forms that
    /// want the container -- a bind, an `is rw` argument, `.VAR` -- are other
    /// opcodes (`IndexVarRef`, `IndexArgRef` toward a binding callee, ...).
    // Cost: O(1) (one tag probe; one element decode for a reference).
    pub(crate) fn decont_native_pos_ref_on_top(&mut self) -> Result<(), RuntimeError> {
        self.hllize_vm_collection_on_top();
        if let Some(reference) = self
            .stack
            .pop_if(|top| crate::runtime::native_pos_ref::is_native_pos_ref(top))
        {
            let value = loan_env!(self, auto_fetch_proxy(&reference))?;
            self.stack.push(value);
        }
        Ok(())
    }

    /// The element cell for a subscript receiver, or `None` for every shape
    /// that is not a direct hit on an existing element of a real `Array`/`Hash`.
    ///
    /// Declining leaves the stack **untouched**, so the caller runs the ordinary
    /// `Index` op verbatim: slices, `Whatever`, junction receivers, `Range`
    /// targets, `postcircumfix` overloads and every other shape stay on the one
    /// implementation that already handles them, rather than being partially
    /// re-derived here.
    ///
    /// `argument` is the ARGUMENT producer's own rule (see
    /// [`Self::exec_index_arg_ref_op`]): an argument position binds the
    /// element's *location*, so a subscript past the end of an array, or a
    /// missing hash key, hands over the deferred vivification token
    /// (`HashEntryRef`) instead of declining. The token creates the element on
    /// the first write through the parameter and never before, which is the
    /// read-safety ADR-0059 Slice 3 needed: `sub f(\x) { x }; f(@a[5])` leaves
    /// `@a` as it was, while `sub g($x is rw) { $x = 9 }; g(@a[5])` grows it
    /// (rakudo: `[1 2 (Any) (Any) (Any) 9]`). A receiver (`@a[5].mut`) is not
    /// a bind and keeps declining.
    fn take_subscript_element_cell(
        &mut self,
        is_positional: bool,
        argument: bool,
    ) -> Option<Value> {
        let n = self.stack.len();
        if n < 2 {
            return None;
        }
        let index = self.stack[n - 1].clone();
        let target = self.stack[n - 2].clone();
        let cell = self.subscript_element_cell(&target, &index, is_positional, argument)?;
        self.stack.pop();
        self.stack.pop();
        Some(Self::bound_aggregate_or_cell(cell))
    }

    /// The container of the element a `handles <AT-POS AT-KEY>` forwarder asks
    /// `delegate` for (#24877), or `None` where the delegate's own method
    /// answers: any other method, and a delegate whose elements are values.
    // Cost: O(1) amortized: one slot promotion, or one hash probe.
    pub(crate) fn delegated_element_container(
        &mut self,
        delegate: &Value,
        target_method: &str,
        args: &[Value],
    ) -> Option<Value> {
        let is_positional = match target_method {
            "AT-POS" => true,
            "AT-KEY" => false,
            _ => return None,
        };
        let [index] = args else {
            return None;
        };
        let delegate = delegate.descalarize();
        let index = index.deref_container();
        self.subscript_element_cell(delegate, &index, is_positional, true)
            .or_else(|| self.element_reference(delegate, &index, is_positional))
    }

    /// The container of the element `index` that `target` holds, or `None`
    /// when its elements are values.
    // Cost: O(1) amortized: one slot promotion, or one hash probe.
    pub(crate) fn held_element_container(
        &mut self,
        target: &Value,
        index: &Value,
        is_positional: bool,
    ) -> Option<Value> {
        self.subscript_element_cell(target.descalarize(), index, is_positional, false)
    }

    /// The location `target[index]` (`target{index}` unless `is_positional`)
    /// names, for [`Self::take_subscript_element_cell`]; `None` for every
    /// shape it does not hand out (see there). Leaves the stack alone.
    // Cost: O(1) amortized: one slot promotion, or one hash probe.
    fn subscript_element_cell(
        &mut self,
        target: &Value,
        index: &Value,
        is_positional: bool,
        argument: bool,
    ) -> Option<Value> {
        let cell = if is_positional {
            // Only a *mutable* array has element locations to hand out. A
            // `List`/`ItemList` element is immutable in raku (`(1,2)[0].mut`
            // dies), so promoting one to a cell would turn a refusal into a
            // silent success — worse than the silent no-op it is today. A
            // `Lazy` array has a location for each element it holds already;
            // the others are the caller's to reify (`take_slice_cells`).
            // Another thread may be restructuring the array (ADR-0068). The
            // guard ends before the index can run code of its own.
            let structure =
                crate::value::container_lock::ContainerStructGuard::acquire_for(None, target);
            let len = match target.view() {
                ValueView::Array(
                    items,
                    crate::value::ArrayKind::Array
                    | crate::value::ArrayKind::ItemArray
                    | crate::value::ArrayKind::Shaped
                    | crate::value::ArrayKind::ItemShaped,
                ) => items.len(),
                ValueView::Array(items, crate::value::ArrayKind::Lazy) => {
                    match index.view() {
                        ValueView::Int(i) if usize::try_from(i).is_ok_and(|i| i < items.len()) => {}
                        _ => return None,
                    }
                    items.len()
                }
                // A `List` item that already IS a container (a `*@a is raw`
                // slurpy's element, which binds the caller's variable; a
                // `($a, 1)` literal) is that location: hand it over as it is.
                // Nothing is promoted, so an immutable value item still
                // declines.
                ValueView::Array(
                    items,
                    crate::value::ArrayKind::List | crate::value::ArrayKind::ItemList,
                ) => {
                    let ValueView::Int(i) = index.view() else {
                        return None;
                    };
                    let item = items.get(usize::try_from(i).ok()?)?;
                    return item.is_container_ref().then(|| item.clone());
                }
                _ => return None,
            };
            drop(structure);
            // `@a[*-1].mut` addresses one element like any other subscript, so
            // the `*` is resolved here the same way the read path resolves it.
            let index = self
                .eval_whatever_code_index(index, len as i64)
                .unwrap_or_else(|| index.clone());
            // `@a[1.7]` and `@a[True]` name the element their `Int` does.
            let index = super::vm_positional_index_key::positional_index_as_int(index);
            let ValueView::Int(i) = index.view() else {
                return None;
            };
            if i < 0 {
                return None;
            }
            if !argument && i as usize >= len {
                return None;
            }
            if crate::value::shaped_array::shaped_array_row(target, i as usize).is_some() {
                return None;
            }
            // `terminal: true`: past the end this is the deferred token, never
            // an eager growth (see the doc comment).
            target.array_slot_ref(i as usize, true)?
        } else {
            // An object hash (`my %h{Any}`) stores `.WHICH`-encoded keys, so the
            // subscript has to be encoded the same way the read path encodes it.
            let object_hash = match target.view() {
                // An immutable `Map`'s element is a value, not a location:
                // an `is rw` parameter must refuse it (#17954), and promoting
                // its leaf would rewrite the published, shared node (#17149).
                // One that is a container already is handed out.
                ValueView::Hash(_) if target.is_immutable_map() => {
                    return super::vm_map_entry_store::map_entry_container(target, index);
                }
                // One key of a hash with several dimensions names no element.
                ValueView::Hash(_)
                    if crate::value::shaped_hash::shaped_hash_dims(target).is_some() =>
                {
                    return None;
                }
                ValueView::Hash(map) => map.key_type.is_some(),
                _ => return None,
            };
            // A list or range index is a slice (`%h<a c>`), not one key: it
            // must not be encoded into a single `"a c"` key.
            if matches!(
                index.view(),
                ValueView::Array(..)
                    | ValueView::Seq(..)
                    | ValueView::Range(..)
                    | ValueView::RangeExcl(..)
                    | ValueView::RangeExclStart(..)
                    | ValueView::RangeExclBoth(..)
                    | ValueView::GenericRange { .. }
            ) && !object_hash
            {
                return None;
            }
            let key = if object_hash {
                crate::runtime::utils::value_which_key(index)
            } else {
                Value::hash_key_encode(index)
            };
            // An object hash remembers the key OBJECT beside its `.WHICH` string;
            // the deferred token writes only the string, so register the object
            // now (`my Array %h{K}; %h{$k}.push(1)` must leave a `K` key).
            if argument && object_hash {
                let mut hash = target.clone();
                hash.with_hash_mut(|gc| {
                    let data = crate::value::gc_data_mut(gc);
                    if !data.map.contains_key(key.as_str()) {
                        data.original_keys
                            .get_or_insert_with(crate::value::ValueMap::default)
                            .insert(key.clone(), index.clone());
                    }
                });
            }
            // A MISSING key hands back the deferred token, exactly like the
            // array arm past the end.
            target.hash_slot_ref(&key, true)?
        };
        match cell.view() {
            ValueView::ContainerRef(_) => {}
            // The deferred token is a location only for an argument; for a
            // receiver it is a read.
            ValueView::HashEntryRef { .. } if argument => {}
            _ => return None,
        }
        Some(cell)
    }

    /// `$list[1..3]` for an immutable List, whose elements are values and have
    /// no container to hand out, and a Range of two small `Int`s within reach:
    /// the List of those elements. False, with the stack untouched, for
    /// anything else.
    // Cost: O(k), k = selected elements.
    fn take_plain_list_span(&mut self) -> bool {
        let [.., target, index] = self.stack.as_slice() else {
            return false;
        };
        let (from, to) = match index.view() {
            ValueView::Range(a, b) if b < i64::MAX => (a, b + 1),
            ValueView::RangeExcl(a, b) => (a, b),
            _ => return false,
        };
        let ValueView::Array(items, kind) = target.view() else {
            return false;
        };
        let (Ok(from), Ok(to)) = (usize::try_from(from), usize::try_from(to)) else {
            return false;
        };
        if !kind.is_immutable_list()
            || items.lazy_tail.is_some()
            || items.has_native_backing()
            || from >= to
            || self.dispatch.lexical_postcircumfix_in_scope()
        {
            return false;
        }
        let Some(span) = items.get(from..to) else {
            return false;
        };
        if span
            .iter()
            .any(|v| v.is_container_ref() || v.is_nil() || matches!(v.view(), ValueView::Scalar(_)))
        {
            return false;
        }
        let list = Value::array(span.to_vec());
        self.dispatch.skip_postcircumfix_overload = false;
        let below = self.stack.len() - 2;
        self.stack.truncate(below);
        self.stack.push(list);
        true
    }

    /// [`Self::take_subscript_slice_cells`] over an array that may still have a
    /// lazy tail: the tail first gives the elements the slice selects.
    // Cost: O(k) amortized, k = selected elements, plus what producing them costs.
    fn take_slice_cells(
        &mut self,
        is_positional: bool,
        bound: bool,
    ) -> Result<Option<Value>, RuntimeError> {
        if is_positional && let [.., target, index] = self.stack.as_slice() {
            let target = target.deref_container();
            if let ValueView::Array(items, _) = target.view()
                && items.lazy_tail.is_some()
                && let Some(reach) = slice_reach(index)
            {
                self.reify_array_to(&target, reach)?;
            }
        }
        self.lazy_index_on_top(
            |vm| vm.stack[vm.stack.len() - 2].clone(),
            bound || !is_positional,
        )?;
        if is_positional && !bound {
            self.list_index_on_top()?;
        }
        Ok(self.take_subscript_slice_cells(is_positional, bound))
    }

    /// Replace the Seq, the Slip or the lazy sequence on top of the stack, the
    /// index of a slice of the Array below it, by the List of its indices. A
    /// lazy one is read up to the end of the array, where its slice stops.
    // Cost: O(k), k = indices, plus what producing them costs.
    fn list_index_on_top(&mut self) -> Result<(), RuntimeError> {
        let [.., target, index] = self.stack.as_slice() else {
            return Ok(());
        };
        let target = target.deref_container();
        let len = match target.view() {
            ValueView::Array(items, _) if items.lazy_tail.is_none() => {
                length_under_lock(&target, &items)
            }
            _ => return Ok(()),
        };
        let index = index.clone();
        let indices = match index.view() {
            ValueView::Seq(_) => {
                self.reify_gather_seq(&index)?;
                self.reify_map_grep_seq(&index)?;
                crate::runtime::utils::value_to_list(&index)
            }
            ValueView::Slip(items) => items.to_vec(),
            ValueView::LazyList(lazy) => match self.lazy_index_prefix_within(&lazy, len) {
                Some(prefix) => {
                    let mut prefix = prefix?;
                    prefix.pop();
                    prefix
                }
                None => return Ok(()),
            },
            _ => return Ok(()),
        };
        if let Some(top) = self.stack.last_mut() {
            *top = Value::array_with_kind(
                crate::gc::Gc::new(crate::value::ArrayData::new(indices)),
                crate::value::ArrayKind::List,
            );
        }
        Ok(())
    }

    /// The locations of the elements of `target` that `keys` name. A list among
    /// the keys gives the List of its own elements' (`@a[(0, 1), 2]`).
    // Cost: O(k) amortized, k = selected elements.
    fn slice_key_cells(
        &mut self,
        target: &Value,
        keys: &[Value],
        is_positional: bool,
    ) -> Option<Vec<Value>> {
        let mut cells = Vec::with_capacity(keys.len());
        for key in keys {
            let key = key.deref_container();
            cells.push(match key.view() {
                ValueView::Array(nested, kind) if is_positional && !kind.is_itemized() => {
                    let nested = self.slice_key_cells(target, &nested.to_vec(), true)?;
                    // A part that names nothing leaves nothing in the slice.
                    if nested.is_empty() {
                        continue;
                    }
                    slice_of_cells(nested, false)
                }
                ValueView::Range(..)
                | ValueView::RangeExcl(..)
                | ValueView::RangeExclStart(..)
                | ValueView::RangeExclBoth(..)
                | ValueView::GenericRange { .. }
                    if is_positional =>
                {
                    let ValueView::Array(items, _) = target.view() else {
                        return None;
                    };
                    let nested: Vec<Value> = if crate::value::flat::is_infinite_range(&key) {
                        if items.lazy_tail.is_some() {
                            return None;
                        }
                        endless_range_in_reach(&key, length_under_lock(target, &items))?
                            .map(Value::int)
                            .collect()
                    } else {
                        crate::runtime::utils::value_to_list(&key)
                    };
                    let nested = self.slice_key_cells(target, &nested, true)?;
                    if nested.is_empty() {
                        continue;
                    }
                    slice_of_cells(nested, false)
                }
                // A range in a `$` is one index, its number of elements, which
                // the ordinary read works out.
                ValueView::Scalar(held) if is_positional && held.is_range() => return None,
                // A `Whatever` element is a selection this producer does not
                // make.
                ValueView::Array(..) | ValueView::Whatever => return None,
                _ => match self.subscript_element_cell(target, &key, is_positional, true)? {
                    // The container of a missing element, which the first store
                    // through it creates.
                    slot if matches!(slot.view(), ValueView::HashEntryRef { .. }) => {
                        slot.into_container_ref()
                    }
                    cell => cell,
                },
            });
        }
        Some(cells)
    }

    /// The containers a slice of a mutable hash by a flat list of keys selects,
    /// the deferred token of each missing one included, or those of all its
    /// values for `*`. `None` for any other receiver or subscript, a key that
    /// the declared key type refuses included.
    // Cost: O(k), k = keys (all of them for `*`), plus a type check of each for
    // a hash with a declared key type.
    pub(super) fn hash_slice_cells(&mut self, hash: &Value, index: &Value) -> Option<Vec<Value>> {
        let ValueView::Hash(map) = hash.view() else {
            return None;
        };
        if hash.is_immutable_map() {
            // Only the entries that are containers already have one.
            let ValueView::Array(keys, _) = index.view() else {
                return None;
            };
            return keys
                .iter()
                .map(|key| super::vm_map_entry_store::map_entry_container(hash, key))
                .collect();
        }
        if matches!(index.view(), ValueView::Whatever) {
            return hash.hash_element_cells(|_, cell| cell);
        }
        let ValueView::Array(keys, _) = index.view() else {
            return None;
        };
        let key_type = map.key_type.as_ref().map(ToString::to_string);
        keys.iter()
            .map(|key| {
                let key = key.deref_container();
                if !matches!(key.view(), ValueView::Str(_) | ValueView::Int(_)) {
                    return None;
                }
                let stored = match &key_type {
                    Some(key_type) => {
                        if !self.type_matches_value(key_type, &key) {
                            return None;
                        }
                        let which = crate::runtime::utils::value_which_key(&key);
                        if !map.map.contains_key(&which) {
                            hash.hash_record_original_key(&which, &key);
                        }
                        which
                    }
                    None => Value::hash_key_encode(&key),
                };
                let slot = hash.hash_slot_ref(&stored, true)?;
                // The container of a missing entry, as an array's slice holds one.
                Some(if matches!(slot.view(), ValueView::HashEntryRef { .. }) {
                    slot.into_container_ref()
                } else {
                    slot
                })
            })
            .collect()
    }

    /// A slice argument (`f(@a[0, 2])`, `f(%h<a c>)`) toward a callee that
    /// binds its argument's location: the `List` of the selected elements'
    /// locations, flagged as a bound slice ([`Value::bound_slice_array`]) so a
    /// whole-value assignment through the parameter distributes over them, as
    /// Rakudo's slice of element containers does (#13786). An empty selection
    /// is a bound slice too, recognised by its flag rather than by its
    /// contents. `None`, with the stack untouched, unless the subscript is a
    /// finite list of plain indices or keys into a real `Array`/`Hash`, or a `*`
    /// over an `Array` (a lazy or junction index and every other shape keep
    /// the ordinary `Index` read).
    ///
    /// A slice that is a value rather than an argument (`bound` false: a
    /// method's receiver, the right side of a `$` assignment) is the plain
    /// `List` of those cells, as rakudo's slice is a `List` of the Array's
    /// Scalars: a write through an element reaches the source, and a later
    /// whole-value assignment to the variable holding it replaces it (#17401).
    // Cost: O(k) amortized, k = selected elements.
    pub(super) fn take_subscript_slice_cells(
        &mut self,
        is_positional: bool,
        bound: bool,
    ) -> Option<Value> {
        let n = self.stack.len();
        if n < 2 {
            return None;
        }
        let index = self.stack[n - 1].clone();
        // A scalar holding the container (`$h{'a', 'b'}`, a chained
        // `%d<a>{'x', 'y'}`) selects from the container it holds.
        let target = if self.stack[n - 2].is_container_ref() {
            self.stack[n - 2].deref_container()
        } else {
            self.stack[n - 2].clone()
        };
        if is_positional && copies_native_slice(&target, &index) {
            return None;
        }
        // A WhateverCode range (`@a[0..*-2]`) is the range it computes from
        // the array's length: its elements' cells are the slice, as for a
        // literal range (Algorithm::GooglePolylineEncoding's
        // `@chunks[0..*-2].map({ $_ = $_ +| 0x20 })`).
        let index = if is_positional && matches!(index.view(), ValueView::Sub(_)) {
            // Only an array has cells; the ordinary read counts a `Seq`.
            if !matches!(target.view(), ValueView::Array(..)) {
                return None;
            }
            self.resolve_whatever_index_for_target(index, Some(&target))
        } else {
            index
        };
        if matches!(index.view(), ValueView::Whatever) {
            let cells = if !is_positional {
                if target.is_immutable_map() {
                    return None;
                }
                target.hash_element_cells(|_, cell| cell)?
            } else if crate::builtins::method_table::is_native_array(&target) {
                return None;
            } else {
                Self::array_element_cells(&target)?
            };
            self.stack.pop();
            self.stack.pop();
            return Some(slice_of_cells(cells, bound));
        }
        let in_reach = match target.view() {
            // An array with a lazy tail does not know its end yet: the
            // ordinary read answers a lazy slice.
            ValueView::Array(items, _) if is_positional && items.lazy_tail.is_none() => {
                endless_range_in_reach(&index, length_under_lock(&target, &items))
            }
            _ => None,
        };
        let keys: Vec<Value> = match index.view() {
            _ if let Some(positions) = in_reach => positions.map(Value::int).collect(),
            ValueView::Array(items, _) => items.to_vec(),
            ValueView::Range(..)
            | ValueView::RangeExcl(..)
            | ValueView::RangeExclStart(..)
            | ValueView::RangeExclBoth(..)
                if !crate::value::flat::is_infinite_range(&index) =>
            {
                crate::runtime::utils::value_to_list(&index)
            }
            _ => return None,
        };
        let cells = self.slice_key_cells(&target, &keys, is_positional)?;
        self.stack.pop();
        self.stack.pop();
        Some(slice_of_cells(cells, bound))
    }

    /// Arm slice 3b's arrival channel for a `CallMethod` whose receiver is
    /// already a container — which, after the producer above, is what a
    /// subscript receiver is.
    ///
    /// `CallMethodMut`'s arming site starts from a *name*; this one starts from
    /// the location itself, so it needs neither `capture_lvalue_invocant_cell`
    /// nor a receiver name. The oracle it consults, and the re-check the binder
    /// performs before consuming the channel, are slice 3b's unchanged.
    ///
    /// `receiver_idx` and `args_from` are stack positions rather than an arity
    /// because the two dispatch opcodes lay the frame out differently:
    /// `CallMethod` is `[receiver, args..]` while `CallMethodDynamic` puts the
    /// runtime method name between them.
    pub(super) fn arm_raw_invocant_arrival_from_receiver(
        &mut self,
        receiver_idx: usize,
        args_from: usize,
        method: &str,
    ) -> bool {
        if !crate::runtime::raw_invocant::any_raw_invocant_method_possible() {
            return false;
        }
        // Both call sites derive these with `checked_sub` against the same
        // stack, so they are in range; read them fallibly anyway rather than let
        // a future caller's arithmetic turn into a panic.
        let Some(target) = self
            .stack
            .get(receiver_idx)
            .filter(|t| t.is_container_ref())
        else {
            return false;
        };
        let target = target.clone();
        let Some(args) = self.stack.get(args_from..).map(<[Value]>::to_vec) else {
            return false;
        };
        // The callee is resolved against the *contained* value: the container is
        // transport, and `@a[0]`'s element is what carries the type whose method
        // is about to run.
        let inner = target.deref_container();
        if !self.method_binds_raw_invocant(&inner, method, &args) {
            return false;
        }
        self.dispatch.raw_invocant_arrival = Some(Box::new(
            crate::vm::vm_raw_invocant_arrival::PendingRawInvocant {
                method: method.to_string(),
                cell: target,
                raw_parameter: true,
                implicit_self: false,
            },
        ));
        true
    }
}

/// The number of leading elements a finite `index` (a Range or a list of plain
/// positions) needs: one past the highest position. `None` for any other index.
// Cost: O(k), k = items of a list index.
fn slice_reach(index: &Value) -> Option<usize> {
    let end = match index.view() {
        ValueView::Range(_, last) | ValueView::RangeExclStart(_, last) => last.checked_add(1)?,
        ValueView::RangeExcl(_, last) | ValueView::RangeExclBoth(_, last) => {
            (last != i64::MAX).then_some(last)?
        }
        ValueView::Array(items, _) if items.lazy_tail.is_none() => {
            let mut end = 0;
            for item in items.iter() {
                let ValueView::Int(position) = item.view() else {
                    return None;
                };
                end = end.max(position.checked_add(1)?);
            }
            end
        }
        _ => return None,
    };
    usize::try_from(end).ok()
}

/// The slice of the containers `cells`: flagged as a bound one, whose
/// assignment distributes over them, or the plain `List` of them.
// Cost: O(1).
fn slice_of_cells(cells: Vec<Value>, bound: bool) -> Value {
    if bound {
        Value::bound_slice_array(cells)
    } else {
        Value::array_with_kind(
            crate::gc::Gc::new(crate::value::ArrayData::new(cells)),
            crate::value::ArrayKind::List,
        )
    }
}

/// Whether the receiver a vivifying subscript is applied to is a location
/// the deferred walk must extend (a token, a scalar cell) or an undefined
/// value, rather than a real `Array`/`Hash` the element cell can be read from.
// Cost: O(1).
fn vivify_target_is_location(target: &Value) -> bool {
    match target.view() {
        ValueView::HashEntryRef { .. } | ValueView::ContainerRef(_) => true,
        ValueView::Nil => true,
        ValueView::Package(p) => p == crate::sym!("Any") || p == crate::sym!("Mu"),
        _ => false,
    }
}
