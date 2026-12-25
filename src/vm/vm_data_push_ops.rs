//! Fast-path `@arr.push(val)` op, split from `vm_data_ops` (§7-8 file split).
use super::*;
use crate::value::{NativeNilStore, RuntimeError};

impl Interpreter {
    /// Storing Nil into a fresh array element resets it to the element
    /// default: `is default(...)` first, then the native element zero, then
    /// the element type object for typed (`my Int @a; @a.push(Nil)` stores
    /// `Int`), else `Any` for untyped. Slips convert per element.
    ///
    /// ADR-0049 slice 4: routed through `assign_store_nil_default` (the same
    /// helper the element-assign ladder and the whole-container list-assign
    /// fixups already use), so `push`/`append`/`unshift`/`prepend`/`splice`
    /// agree with plain element assignment on which default a `Nil` decays
    /// to — this used to only check the declared TYPE via
    /// `element_constraint_for` (ADR-0042 slice 1's routing) and therefore
    /// silently ignored a container's own `is default(...)` value, storing
    /// the bare `Any` element instead: `my @a is default(42) = 1,2,3;
    /// @a.push(Nil); @a.raku` stored `[1, 2, 3, Any]` where raku stores
    /// `[1, 2, 3, 42]` (the read-side `@a[3]` already answered `42` before
    /// this fix, via a DIFFERENT, unrelated read-chokepoint compensation for
    /// in-range `Any` elements — see ADR-0049 §8's Row 29 follow-up note —
    /// but `.raku`/`eqv`/`.List` all read the raw stored element, so the
    /// mismatch was real and visible there).
    fn push_nil_to_elem_default(
        &mut self,
        decl: StoreDecl<'_>,
        target_name: &str,
        val: Value,
    ) -> Result<Value, RuntimeError> {
        // A type object is refused by a native element too (#21395).
        let has_nil = match val.view() {
            ValueView::Slip(items) => items.iter().any(crate::value::native_store_refuses),
            _ => crate::value::native_store_refuses(&val),
        };
        if !has_nil {
            return Ok(val);
        }
        let target = self
            .env()
            .get(target_name)
            .cloned()
            .unwrap_or_else(|| Value::real_array(Vec::new()));
        // A native element refuses the `Nil` (#21189).
        let default = self
            .assign_store_nil_default(decl, target_name, &target)
            .map_err(|native| {
                let refused = match val.view() {
                    ValueView::Slip(items) => native.with_first_refused(items.iter()),
                    _ => native.with_got(val.clone()),
                };
                refused.into_error(crate::value::NativeNilStoreOp::Push)
            })?;
        Ok(match val.view() {
            ValueView::Slip(items) => Value::slip(
                items
                    .iter()
                    .map(|v| {
                        if v.is_nil() {
                            default.clone()
                        } else {
                            v.clone()
                        }
                    })
                    .collect(),
            ),
            _ if val.is_nil() => default,
            _ => val,
        })
    }

    /// Fast path for @arr.push(val) — directly appends to the array Arc.
    // Cost: O(1) amortized (in-place `ArrayData::push` on the shared node, which
    // appends behind a pending front head offset without compacting it); O(k) for
    // a pushed Slip of k elements.
    pub(super) fn exec_array_push_op(
        &mut self,
        code: &CompiledCode,
        target_name_idx: u32,
        target_slot: Option<u32>,
        value_source_idx: Option<u32>,
    ) -> Result<(), RuntimeError> {
        let target_name = crate::vm::vm_value_helpers::const_str(code, target_name_idx);
        let target_sym = code.const_sym(target_name_idx);
        let decl = self.store_decl(code, target_slot, false);
        // A variable trait replaces the declaration's plain Array with a
        // custom positional container. Its name-keyed env mirror can still
        // hold the initializer's Array while the local slot already holds
        // the custom value. Preserve the env path for reference pushes so an
        // argument that aliases the target (including `@a.push(@a)`) keeps
        // its established cell identity.
        let argument_aliases_target = self
            .stack
            .last()
            .and_then(|source| {
                let target = self.push_target(decl, target_sym)?.clone().into_deref();
                let source = source.clone().into_deref();
                Some(crate::vm::vm_var_assign_computed_attr::same_container_arc(
                    &source, &target,
                ))
            })
            .unwrap_or(false);
        let slot_target = (!argument_aliases_target)
            .then(|| target_slot.and_then(|slot| self.locals.get(slot as usize)))
            .flatten();
        let dispatch_target = slot_target
            .filter(|value| {
                matches!(
                    value.view(),
                    ValueView::Instance { .. }
                        | ValueView::Mixin(..)
                        | ValueView::CustomTypeInstance(..)
                )
            })
            .or_else(|| self.push_target(decl, target_sym))
            .or(slot_target)
            .cloned()
            .unwrap_or(Value::NIL);
        // A composed aggregate's roles may override `push` (#21224).
        let dispatch_target =
            Self::aggregate_current_view(&dispatch_target).unwrap_or(dispatch_target);
        // ADR-0040's store boundary, Proxy half: the pushed element is a
        // `Scalar` container, so a `Proxy` is FETCHed on the way in exactly as
        // `@a[0] = $p` is. Done before the branches below, each of which pops
        // the value for its own store path.
        // A raw BOOT scalar box pushed as an element is its high-level value
        // (#12881).
        if let Some(top) = self.stack.last_mut()
            && top.is_boot_scalar_box()
        {
            *top = top.clone().hllize_for_binding();
        }
        if self.stack.last().is_some_and(Value::is_proxy_value) {
            let val = self.stack.pop().unwrap_or(Value::NIL);
            let val = self.fetch_proxy_for_store(val)?;
            self.stack.push(val);
        }
        // An `Array` with a lazy tail (ADR-19760) cannot be pushed to: there
        // is no end to append after. raku throws `X::Cannot::Lazy` ("Cannot
        // push to a lazy list onto a Array").
        if let Some(target) = self.push_target(decl, target_sym)
            && target
                .with_array_inplace(|data, _| data.is_lazy())
                .unwrap_or(false)
        {
            let _ = self.stack.pop();
            return Err(RuntimeError::cannot_lazy_with_action("push to", "Array"));
        }
        // `my @a := (1,2,3); @a.push(4)` must be rejected the same way a
        // scalar bind is (`my $a := (1,2,3); $a.push(4)`, already caught by
        // `call_method_mut_with_values`'s immutable-list check): `:=`-binding
        // an `@`-var to a List literal preserves the source's `ArrayKind::List`
        // (see `bind_positional_value` in `vm_var_assign_set_local.rs`), so
        // `env[target_name]` is `ValueView::Array(_, ArrayKind::List)` here --
        // but this fast path's `is_simple_array` check below (`matches!(...,
        // ValueView::Array(..))`) accepts ANY array kind, so it mutated the
        // supposedly-immutable List in place without ever reaching that check.
        // Checked before the (also kind-blind) `shared_vars_active` branch so
        // both single-threaded and threaded programs reject it alike.
        if let Some(ValueView::Array(_, kind)) = self.push_target(decl, target_sym).map(Value::view)
            && !kind.is_real_array()
        {
            let _ = self.stack.pop();
            return Err(
                crate::runtime::methods_signature_errors::make_x_immutable_error("push", "List"),
            );
        }
        // Shared (threaded) context: route an Array push through the atomic
        // shared store so concurrent `@a.push` from multiple threads serialize
        // under the shared_vars write lock instead of clobbering each other's
        // stale local snapshots (lost update). Non-Array targets keep the
        // interpreter fallback.
        if self.threads.shared_vars_active {
            let val = self.stack.pop().unwrap_or(Value::NIL);
            let val = self.push_nil_to_elem_default(decl, target_name, val)?;
            // The declared element type governs this push exactly as it does the
            // single-threaded one below. `shared_vars_active` latches on for the
            // rest of the process at the first `start`, so without this a
            // `my uint32 @W` stopped truncating to 32 bits once ANY thread had
            // been spawned anywhere — and `Digest::SHA1`, whose message schedule
            // relies on that truncation, then produced a silently wrong digest.
            let val = self.checked_push_element(decl, target_name, target_sym, val)?;
            let target = dispatch_target.clone();
            // Track B/Track C: a `state @a` under an active thread context is a
            // shared `ContainerRef` cell. Push INTO the cell under its lock
            // (COW of the inner node keeps escaped snapshots immutable), so
            // every holder — other calls, other threads, the state store —
            // sees the append. Previously this fell through to the plain
            // method dispatch with the raw cell as invocant and failed with
            // "No such method 'push'" once the cell was non-empty.
            if let ValueView::ContainerRef(cell) = target.view() {
                let is_cell_array = matches!(
                    cell.lock().unwrap_or_else(|e| e.into_inner()).view(),
                    ValueView::Array(..)
                );
                if is_cell_array {
                    // ADR-0040 slice 1: itemize per element, after Slip
                    // expansion, so arity is unaffected and only the stored
                    // value gains the Scalar-container property.
                    let items: Vec<Value> = match val.view() {
                        ValueView::Slip(items) => {
                            items.iter().cloned().map(Self::itemize_value).collect()
                        }
                        _ => vec![Self::itemize_value(val)],
                    };
                    // The cell the alias chain ends at, under its and its
                    // node's stripes (ADR-0068 §17), and the write lands in
                    // place so every holder of the node sees it (#13078; see
                    // `celled_array_mutate`).
                    let cell = Self::value_cell_of(&cell);
                    let _structure =
                        crate::value::container_lock::ContainerStructGuard::acquire_for_celled(
                            &cell,
                        );
                    let mut guard = cell.lock().unwrap_or_else(|e| e.into_inner());
                    (*guard).with_array_mut(|arc, _| {
                        // SAFETY: the cell's and the node's stripes and the
                        // cell's mutex are held, so no other thread mutates or
                        // walks the node through a guarded reader, and no
                        // borrow into it is live on this thread.
                        let data = unsafe { crate::value::gc_contents_mut(arc) };
                        data.extend(items);
                    });
                    let result = guard.clone();
                    drop(guard);
                    self.stack.push(result);
                    return Ok(());
                }
            }
            // Only a plain lexical `@name` (not an attribute `@!x`/`@.x` or other
            // twigil'd form) has a single shared identity across threads, so only
            // it may funnel into the name-keyed atomic shared store — and only
            // when this frame can actually be racing: a worker thread (where the
            // whole point is to serialize concurrent appends), or a name that is
            // GENUINELY shared already. The store is keyed by NAME, so routing a
            // *main-thread* frame-local `my @a` through it detaches it from every
            // other binding of the same container — a `my @t := @a` alias keeps
            // the original node while the push lands under
            // `__mutsu_atomic_arr::@a`. `shared_vars_active` never goes back to
            // false, so without this gate every array push in a program that once
            // spawned a thread is name-keyed. Mirrors the "genuinely shared" gate
            // `assign_array_elem_to_shared_var` already applies. A name this
            // lineage re-declared is frame-local on a worker thread too — the
            // store is keyed by name for the WHOLE process, so a worker's own
            // `my @a` would otherwise be the parent's `@a`.
            if matches!(target.view(), ValueView::Array(..) | ValueView::Nil)
                && Self::is_plain_lexical_array_name(target_name)
                && self.container_lane_applies(target_name)
                && (self.io.is_thread_clone() || self.array_name_is_shared(target_name))
            {
                // ADR-0040 slice 1: itemize per element, after Slip expansion.
                let items: Vec<Value> = match val.view() {
                    ValueView::Slip(items) => {
                        items.iter().cloned().map(Self::itemize_value).collect()
                    }
                    _ => vec![Self::itemize_value(val)],
                };
                let result = self.shared_array_extend(target_name, items, false);
                self.stack.push(result);
                return Ok(());
            }
            let result = match self.push_by_value_row(&target, &val) {
                Some(result) => result?,
                None => self.try_compiled_method_or_interpret(target, "push", vec![val])?,
            };
            self.stack.push(result);
            return Ok(());
        }
        // A jagged array whose first dimension has a set length (`my @a[2;*]`,
        // #19282) refuses to grow, as a shaped one does.
        if self
            .push_target(decl, target_sym)
            .and_then(|t| t.with_deref(crate::value::shaped_array::jagged_array_shape))
            .is_some_and(|shape| shape[0].is_some())
        {
            return Err(RuntimeError::illegal_on_fixed_dimension_array("push"));
        }
        // A shaped array refuses to grow: `push` on it is always
        // `X::IllegalOnFixedDimensionArray`, as for the jagged case above.
        if let Some(ValueView::Array(_, kind)) = self.push_target(decl, target_sym).map(Value::view)
            && kind == crate::value::ArrayKind::Shaped
        {
            return Err(RuntimeError::illegal_on_fixed_dimension_array("push"));
        }
        let mut val = {
            let popped = self.stack.pop().unwrap_or(Value::NIL);
            self.push_nil_to_elem_default(decl, target_name, popped)?
        };
        // A pushed element is a COPY of the value, never the container it was
        // read out of -- only a bind aliases. The pushed expression can still
        // BE a first-class element cell whenever it came from a read that does
        // not decontainerize (a method return, most visibly `.value` on a Pair
        // carrying an element container, ADR-0036), and storing that cell would
        // make every later write to the source rewrite the pushed element.
        // Skipped when `value_source_idx` is set: that is the reference-push
        // shape (`@a.push(@b)`), which deliberately shares a cell just below.
        if value_source_idx.is_none() {
            val = val.into_deref();
        }

        // Reference push (`@a.push(@b)` / `@a.push(%h)`): Raku's non-flattening
        // `**@` slurpy stores the container itself, so later mutations of the
        // source (`@b.push(4)`, `@b[0]=v`, `@b=(...)`) must propagate to the
        // stored element. Share a `ContainerRef` cell between the source variable
        // and the pushed element (the same mechanism as a whole-container `:=`
        // bind). Reuse the source's existing cell if it already has one.
        if let Some(src_idx) = value_source_idx
            && matches!(val.view(), ValueView::Array(..) | ValueView::Hash(..))
        {
            let src_name = crate::vm::vm_value_helpers::const_str(code, src_idx).to_string();
            let existing_cell = self
                .get_env_with_main_alias(&src_name)
                .or_else(|| {
                    self.find_local_slot(code, &src_name)
                        .map(|s| self.locals[s].clone())
                })
                .and_then(|v| match v.view() {
                    ValueView::ContainerRef(cell) => Some(cell.clone()),
                    _ => None,
                });
            let cell = existing_cell.unwrap_or_else(|| {
                let cell = crate::gc::Gc::new(crate::value::ContainerCell::new(val.clone()));
                let cell_val = Value::container_ref(cell.clone());
                self.set_env_with_main_alias(&src_name, cell_val.clone());
                self.update_local_if_exists(code, &src_name, &cell_val);
                cell
            });
            // ADR-0040 slice 1: the pushed ELEMENT (read back via `@a[i]`)
            // is itemized -- `@a.push(@b); @a[0].raku` is `$[1, 2]` in
            // raku, not `[1, 2]` -- even though `@b` read directly stays
            // bare (`@b.raku` is `[1, 2]`). The itemization must land on the
            // `ContainerRef` VALUE itself (the `ContainerRefItemized` tag),
            // not as an outer `Scalar` wrapper around it: the cell's content
            // is untouched either way, so `@b`'s own binding (a plain,
            // non-itemized `ContainerRef` to the SAME cell) is unaffected,
            // but a `Scalar`-wrapped `ContainerRef` is invisible to
            // `Value::with_deref`/`deref_container` (which only unwraps a
            // bare `ContainerRef`/`ContainerView`, per their match arms) --
            // a `for @a -> @row { for @row -> $x {...} }` or
            // `@row.hyper(:batch(1)).map: -> $x {...}` over such an element
            // then binds `$x`/`@row`'s iteration to the whole wrapped Array
            // as ONE item instead of flattening it, since every reader that
            // derefs through a container (the `for`-loop `@`-param bind
            // above, `.hyper`, `.map`) never sees past the `Scalar` layer to
            // find the itemized `ContainerRef` underneath.
            val = Value::container_ref_itemized(cell);
        }

        // Empty (empty Slip) means nothing to push -- return the array as-is.
        if let ValueView::Slip(items) = val.view()
            && items.is_empty()
        {
            let result = self
                .push_target(decl, target_sym)
                .cloned()
                .unwrap_or(Value::NIL);
            self.stack.push(result);
            return Ok(());
        }

        // The declared element type governs the push whatever SHAPE the target
        // has. It is checked and applied here, above the target dispatch, because
        // a plain lexical does not stay a plain `Array` for a program's whole
        // life: once any `start` runs, `shared_vars_active` wraps lexicals in a
        // `ContainerRef` cell, which took the `!is_simple_array` branch below and
        // skipped both. `my uint32 @W` therefore stopped truncating to 32 bits
        // after the first thread spawned anywhere in the process — and since
        // `Digest::SHA1`'s message schedule relies on that truncation, a `sha1`
        // call after any `start` silently produced a WRONG digest.
        let val = self.checked_push_element(decl, target_name, target_sym, val)?;

        // The reference-push path above may replace a plain env value with a
        // shared cell. Re-read that live target before choosing the native
        // array path, while retaining the declaration-slot target when it is
        // the custom container behind an env mirror.
        let current_target = self
            .push_target(decl, target_sym)
            .cloned()
            .unwrap_or_else(|| dispatch_target.clone());
        let effective_target = if matches!(dispatch_target.view(), ValueView::Array(..))
            && !matches!(current_target.view(), ValueView::Array(..))
        {
            current_target
        } else {
            dispatch_target
        };
        let is_simple_array = matches!(effective_target.view(), ValueView::Array(..));
        if !is_simple_array {
            let target = effective_target;
            // Phase 2 Stage 2: a `:=`-cell-bound variable (`@x[0] := @b` /
            // `%h<k> := @b`) or a Slice 2a `=`-array-shared scalar (`$n = @z`)
            // holds a shared `ContainerRef` cell. Mutate the array INSIDE the
            // cell with COW (`Arc::make_mut`) — mirroring the simple-array path
            // below — so a copy made out of this cell (`my @copy = @z`), which
            // shares the inner Arc, is detached rather than mutated in place.
            // The shared cell itself keeps every alias coherent.
            if let ValueView::ContainerRef(cell) = target.view() {
                let cell = cell.clone();
                let guard = cell.lock().unwrap();
                let inner = guard.clone();
                drop(guard);
                // A cell whose content is ITSELF a cell is what a `:=` rebind
                // of this name leaves behind (the new binding's cell is stored
                // *through* the old one so the old cell's holders follow it).
                // Collapse the chain, or the push dispatches on a container
                // instead of the Array it holds and dies with "No such method
                // 'push'" (#8759). `into_deref` is a no-op for every other
                // shape.
                let inner = inner.into_deref();
                // Container identity (§3): write through the shared backing
                // node so by-value holders of the same array observe the push.
                let mut val_slot = Some(val);
                // ADR-0040 slice 1: itemize per element, after Slip expansion.
                let pushed = inner
                    .with_array_inplace(|data, _| {
                        let val = val_slot.take().expect("push value present");
                        match val.view() {
                            ValueView::Slip(slip_items) => {
                                data.extend(slip_items.iter().cloned().map(Self::itemize_value))
                            }
                            _ => data.push(Self::itemize_value(val)),
                        }
                    })
                    .is_some();
                if pushed {
                    self.stack.push(inner);
                    return Ok(());
                }
                // Non-array inner (e.g. Hash): generic clone-and-write-back.
                let val = val_slot.take().expect("push value present");
                // An object keeps its place: what its `push` returns is only the
                // value of the call.
                let is_object = matches!(
                    inner.view(),
                    ValueView::Instance { .. }
                        | ValueView::Mixin(..)
                        | ValueView::CustomTypeInstance(..)
                );
                let result = self.try_compiled_method_or_interpret(inner, "push", vec![val])?;
                if !is_object {
                    cell.store(result.clone());
                }
                self.stack.push(result);
                return Ok(());
            }
            let result = self.try_compiled_method_or_interpret(target, "push", vec![val])?;
            self.stack.push(result);
            return Ok(());
        }

        let mut val_slot = Some(val);
        // Container identity (§3): append through the shared backing node —
        // no COW, no local-slot zeroing dance — so every by-value holder of
        // the same array (a `(0, @a)` capture, an element) sees the push.
        // ADR-0040 slice 1: itemize per element, after Slip expansion.
        let target = self.push_target(decl, target_sym).cloned();
        let pushed = target.as_ref().and_then(|v| {
            v.with_array_inplace(|data, _| {
                let val = val_slot.take().expect("push value present");
                match val.view() {
                    ValueView::Slip(slip_items) => {
                        data.extend(slip_items.iter().cloned().map(Self::itemize_value))
                    }
                    _ => data.push(Self::itemize_value(val)),
                }
            })
        });
        let result = match pushed {
            Some(()) => target.expect("array target present"),
            None => {
                let val = val_slot.take().expect("push value present");
                // Auto-vivify: create new array
                let arr = match val.view() {
                    ValueView::Slip(slip_items) => Value::real_array(
                        slip_items
                            .iter()
                            .cloned()
                            .map(Self::itemize_value)
                            .collect(),
                    ),
                    _ => Value::real_array(vec![Self::itemize_value(val)]),
                };
                self.store_push_target(decl, target_name, arr.clone());
                arr
            }
        };

        // Keep the local slot coherent with env (dual-store write-through).
        self.update_local_if_exists(code, target_name, &result);

        self.stack.push(result);
        // Slice 6.3 step 2: no env_dirty mark. This native push path mutates only
        // `target_name` in env and has already reverse-write-through'd the result
        // into its local slot just above, so the caller's slot is coherent — a
        // pull would be redundant. (The interpreter-fallback push branches above,
        // for shared/shaped/non-simple-array targets, keep their conservative mark.)
        Ok(())
    }

    /// Type-check a pushed value (or every element of a pushed `Slip`) against
    /// the declared element type of `target_name`, and answer what to store
    /// (a coercion type converts it). A no-op for an untyped array.
    ///
    /// ADR-0042 slice 1: the constraint comes from `element_constraint_for`
    /// (the container's own embedded metadata first, the by-name lane only as
    /// a fallback) — this is the hot `@a.push` chokepoint the ADR names for
    /// the bench-CI watch.
    fn checked_push_element(
        &mut self,
        decl: StoreDecl<'_>,
        target_name: &str,
        target_sym: Symbol,
        val: Value,
    ) -> Result<Value, RuntimeError> {
        let target = self
            .push_target(decl, target_sym)
            .cloned()
            .unwrap_or(Value::NIL);
        let Some(type_name) = self.element_constraint_for_decl(decl, target_name, &target) else {
            return Ok(val);
        };
        // Owned clone of the Slip backing (a view guard's borrow cannot
        // outlive the match), so the item refs stay valid for the loop.
        let slip_items: Option<std::sync::Arc<Vec<Value>>> = match val.view() {
            ValueView::Slip(items) => Some(match items.owned_arc() {
                Some(arc) => arc.clone(),
                None => std::sync::Arc::new(items.to_vec()),
            }),
            _ => None,
        };
        let items_to_check: Vec<&Value> = match &slip_items {
            Some(items) => items.iter().collect(),
            None => vec![&val],
        };
        if NativeNilStore::for_type(&type_name).is_some() {
            let items = items_to_check.into_iter().cloned().collect();
            let mut growth = self.native_growth(&type_name, "push", items);
            return match (growth.refused, &slip_items) {
                (Some(refused), _) => Err(refused),
                (None, Some(_)) => Ok(Value::slip(growth.values)),
                (None, None) => Ok(growth.values.pop().unwrap_or(val)),
            };
        }
        for item in items_to_check {
            if !self.declared_type_accepts(&type_name, item)? {
                // A rejected element push reports "for an element of @a"
                // (matching rakudo and the interpreter's other array-mutator
                // paths), not the scalar "in assignment to @a" wording.
                return Err(self.type_check_element_failure(target_name, &type_name, item));
            }
        }
        if !type_name.ends_with(')') {
            return Ok(val);
        }
        match slip_items {
            Some(items) => Ok(Value::slip_arc(std::sync::Arc::new(
                self.coerced_elements(&type_name, items.to_vec())?,
            ))),
            None => self.coerced_element(&type_name, val),
        }
    }

    /// The native integer (or `num32`) element type of the array variable `name`, if any.
    ///
    /// ADR-0042 slice 1: routed through `element_constraint_for` (see
    /// `check_push_element_type`), so the container's own metadata answers
    /// first.
    pub(crate) fn native_int_element_constraint(
        &mut self,
        decl: StoreDecl<'_>,
        name: &str,
    ) -> Option<String> {
        // A declared local keeps its container in its slot; the env mirror of a
        // scalar-held one (`my $a := array[uint8].new`) can lag behind it.
        let target = decl
            .and_then(|(_, idx)| self.locals.get(idx))
            .filter(|slot_val| !slot_val.is_nil())
            .cloned()
            .or_else(|| self.env().get(name).cloned())
            .unwrap_or(Value::NIL);
        let constraint = self.element_constraint_for_decl(decl, name, &target)?;
        (crate::runtime::native_types::is_native_int_type(&constraint) || constraint == "num32")
            .then_some(constraint)
    }

    /// Wrap every element of a multi-argument push/append onto a native integer
    /// array (`my uint8 @e; @e.push(1, 300, 2)` stores `1, 44, 2`). A value
    /// that fits no native integer is left for the store to refuse.
    pub(crate) fn wrap_native_int_items(
        &mut self,
        decl: StoreDecl<'_>,
        name: &str,
        items: Vec<Value>,
    ) -> Vec<Value> {
        let Some(constraint) = self.native_int_element_constraint(decl, name) else {
            return items;
        };
        items
            .into_iter()
            .map(|v| {
                if matches!(v.view(), ValueView::BigInt(_)) {
                    return v;
                }
                Self::wrap_native_int_by_constraint(&constraint, v.clone()).unwrap_or(v)
            })
            .collect()
    }
}
