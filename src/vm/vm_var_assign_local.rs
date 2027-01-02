use super::*;
use crate::symbol::Symbol;
use crate::value::ValueMap;

impl Interpreter {
    /// The value an `@`/`%` assignment stores from `raw`: a Seq that still
    /// has elements to produce is reified (a lazy user iterator becomes a
    /// lazy array), as the statement-form `SetLocal` does. Anything else is
    /// returned as it is.
    // Cost: O(1) for a non-Seq or a reified Seq; otherwise the Seq's pull.
    pub(super) fn reify_seq_for_aggregate_assign(
        &mut self,
        name: &str,
        raw: Value,
    ) -> Result<Value, RuntimeError> {
        if !(name.starts_with('@') || name.starts_with('%')) {
            return Ok(raw);
        }
        let ValueView::Seq(body) = raw.view() else {
            return Ok(raw);
        };
        // An itemized Seq is the array's one element, unread.
        if !body.needs_touch() || name.starts_with('@') && body.view().is_item() {
            return Ok(raw);
        }
        crate::value::SeqBody::drop_grep_aliasing_if_unshared(&body);
        if name.starts_with('%') {
            crate::value::SeqBody::copy_pair_values_if_unshared(&body);
        }
        if name.starts_with('@')
            && let Some(lazy_array) = self.lazy_array_from_seq(&body)?
        {
            return Ok(lazy_array);
        }
        let body = std::sync::Arc::clone(&body);
        self.pull_stored_seq(&raw, &body)?;
        Ok(raw)
    }

    /// Pull a Seq over an iterator nothing has read yet, so that its elements
    /// can be copied. An iterator that says it is lazy is not run: the answer
    /// is then the lazy array that reads it.
    // Cost: O(1) for any other Seq; otherwise the iterator's pull.
    pub(super) fn lazy_array_of_unread_iterator(
        &mut self,
        body: &std::sync::Arc<crate::value::SeqBody>,
    ) -> Result<Option<Value>, RuntimeError> {
        if body.unpulled_iterator().is_none() {
            return Ok(None);
        }
        let lazy = self.lazy_array_from_seq(body)?;
        if lazy.is_none() {
            self.pull_seq_body(body)?;
        }
        Ok(lazy)
    }

    pub(crate) fn exec_assign_expr_local_op_inner(
        &mut self,
        code: &CompiledCode,
        idx: u32,
    ) -> Result<(), RuntimeError> {
        let idx = idx as usize;
        // The hot expression-form `($x = <scalar>)` store — `nqp::stmts(($i =
        // nqp::sub_i($i, 1)), ...)` in a loop body — takes the statement-form
        // `SetLocal` scalar lane, which decides from the slot's compile-time
        // descriptor and the program's latches that none of the cascade below
        // applies. The one check this form owns and `SetLocal` gets from a
        // separate `CheckReadOnly` op is asked first: a readonly name declines
        // the lane, and the cascade raises the error at its usual point.
        if self.assign_expr_local_scalar_fast(code, idx) {
            return Ok(());
        }
        // ADR-0058: assigning a Seq to an `@`/`%` target reifies it (raku list
        // semantics) — the same rule `exec_set_local_op_inner` applies to the
        // `my @a = SEQ` declaration form. This is the plain reassignment form
        // (`(@p = (^5).map: {...}).tail`).
        if let Some(sigil @ ('@' | '%')) = code.locals[idx].chars().next() {
            self.own_stack_top_seq_for_store(sigil)?;
            if let Some(top) = self.stack.last().cloned() {
                self.reify_map_grep_seq(&top)?;
            }
        }
        // Slice 2a/2b: `$scalar = @arr` / chained `$r = $q` reassignment (the
        // VarDecl form goes through `exec_set_local_op`). Promote the source
        // container to a shared `ContainerRef` cell so structural mutation through
        // either name is seen by both (raku reference semantics), then leave the
        // value on the stack (assignment is an expression). No-op when the source
        // does not deref to an Array/Hash (a plain `$x = $y` stays a copy).
        let array_share_source = self.array_share_source().take();
        if self.array_share_context().get() {
            self.array_share_context().set(false);
            if let Some(src) = array_share_source {
                let val = self.stack.pop().unwrap_or(Value::NIL);
                if val.with_deref(|v| matches!(v.view(), ValueView::Array(..) | ValueView::Hash(_)))
                    && {
                        let name = &code.locals[idx];
                        !name.starts_with('@') && !name.starts_with('%') && !name.starts_with('&')
                    }
                    && self.share_store_keeps_value(code, idx, &val)?
                {
                    self.array_share_assign(code, idx, val.clone(), src, false)?;
                    self.stack.push(val);
                    return Ok(());
                }
                // Not an array-share (plain scalar source / `@`/`%` target): push back.
                self.stack.push(val);
            }
        }
        // If the current local is a Proxy, or shares one with another variable
        // (`my $g := $proxy`), invoke STORE instead of overwriting
        if let Some(proxy_val) = crate::vm::vm_call_helpers::bound_proxy(&self.locals[idx])
            && let ValueView::Proxy { storer, .. } = proxy_val.view()
            && !storer.is_nil()
        {
            let val = self.stack.pop().unwrap_or(Value::NIL);
            // STORE only: the value pushed below is the container, FETCHed
            // when something reads it (#18337).
            loan_env!(self, store_proxy_lvalue(&proxy_val, val.clone()))?;
            // A Proxy STORE wrote the referent caller lexical by name. For
            // substr-rw/subbuf-rw/undefine the STORE recorded the referent precisely
            // (`record_caller_var_writeback`); drain it here so the slot refreshes
            // (see the other Proxy-STORE assign site).
            self.apply_pending_rw_writeback(code);
            // Assignment is an expression yielding the container: `($p = 42)`
            // is the Proxy itself, whose FETCH answers when something reads it
            // (not the assigned value, and not whatever the STORE block itself
            // returned).
            self.stack.push(self.locals[idx].clone());
            return Ok(());
        }

        // A tied `%h`/`@a` (`my %h is Foo` where Foo `does Associative`) routes
        // `%h = ...` through the class's `STORE`, preserving the tied instance,
        // instead of replacing it with a plain Hash (Raku semantics for a
        // custom-typed container variable). Same shape as the Proxy STORE above.
        if let Some(()) = self.maybe_tied_store_reassign(code, idx)? {
            return Ok(());
        }

        // A sigilless `\target` bound to a multi-dim slice lvalue distributes a
        // whole-value assignment (`target = values`) element-wise through its
        // leaf cells — the raw analogue of the `@slice := @array[1,2]; @slice =
        // ...` bound-slice write-through below (gated on the bind-time marker,
        // NOT "elements are cells", to avoid colliding with `.grep`'s rw-topic
        // cell promotion).
        {
            let name = code.locals[idx].clone();
            let holder = self.locals[idx].clone();
            if let Some(rhs) = self.stack.last().cloned()
                && let Some(res) = self.distribute_bound_multidim_slice(&name, &holder, &rhs)
            {
                // The RHS is both the distributed source and the assignment
                // result; leave it on the stack top as the expression value.
                res?;
                return Ok(());
            }
        }

        // First write through a missing-key bind (a local holding a
        // `HashEntryRef` deferred token, e.g. a `\target` bound to
        // `%h{$a;$b;$c}` with a not-yet-existent key): materialize the path
        // into a shared `ContainerRef` cell. Mirrors the statement-form
        // `SetLocal` path; without this the expression-context assignment
        // (`(target = v)`) replaces the token and the hash never sees the write.
        if matches!(self.locals[idx].view(), ValueView::HashEntryRef { .. }) {
            let raw = self.stack.pop().unwrap_or(Value::NIL);
            // The entry becomes a Scalar container, so the value is stored
            // itemized, as the statement form stores it: `($p = {})` left a
            // bare Hash in the entry, and the bound `$p` then passed as an
            // aggregate with no container to an `is rw` parameter (#21441).
            let name = &code.locals[idx];
            let val = if name.starts_with(['@', '%']) {
                raw.clone()
            } else {
                Self::itemize_scalar_store(name, raw.clone())
            };
            if self.materialize_bound_slot_to_cell(code, idx, val.clone())? {
                self.stack.push(val);
                return Ok(());
            }
            self.stack.push(raw);
        }

        let raw_val = self.stack.pop().unwrap_or(Value::NIL);
        // `=` copies: an element container that came straight off a call
        // (`$v = $it.pull-one`, `$v = @a.values[1]`) is decontainerized, as
        // the statement-form `SetLocal` does. Kept raw, the slot held the
        // SOURCE element's cell, so the next assignment to the variable — a
        // `while $it.pull-one -> \r` loop re-binding its parameter each
        // iteration — wrote into the source array (Text::CSV `90_csv.t`).
        let raw_val = if raw_val.is_container_ref()
            || matches!(raw_val.view(), ValueView::HashEntryRef { .. })
        {
            raw_val.deref_container()
        } else {
            raw_val
        };
        let name = &code.locals[idx];
        self.check_whole_store_readonly(name, Symbol::intern(name))?;
        // `%m .= grep(...)` on a Map is refused, as the statement-form
        // `SetLocal` does.
        if name.starts_with('%')
            && let Some(refusal) = crate::vm::vm_check_read_only::immutable_associative_assignment(
                name,
                &self.locals[idx],
            )
        {
            return Err(refusal);
        }
        // An `@` name bound to a List, a Range or a Blob is stored into, not
        // replaced, as the statement-form `SetLocal` decides
        // (`vm_bound_list_store`). The assignment's value is the bound List.
        if name.starts_with('@')
            && crate::vm::vm_bound_list_store::is_bound_positional_store_target(&self.locals[idx])
        {
            let holder = self.locals[idx].clone();
            self.store_into_bound_positional(&holder, &raw_val)?;
            self.stack.push(holder.into_deref());
            return Ok(());
        }
        let raw_val = if name.starts_with('@')
            && self.locals[idx]
                .with_deref(crate::runtime::utils::shaped_array_shape)
                .is_some()
        {
            crate::vm::vm_var_assign_ops::shaped_store_source(raw_val)?
        } else {
            raw_val
        };
        // A not-yet-run Seq (a gather, a `.map`) is read here, as the
        // statement-form `SetLocal` reads it: the coercions below read stored
        // elements only, so `(@a = gather { take 1 })` stored nothing (#21365).
        let raw_val = self.reify_seq_for_aggregate_assign(name, raw_val)?;
        // Other threads may restructure the source (ADR-0068).
        let raw_val = if name.starts_with('@') {
            crate::value::container_read::assigned_list(raw_val)
        } else {
            raw_val
        };
        let mut val = if name.starts_with('%') {
            let decl = self.local_store_decl(code, idx);
            self.coerce_hash_var_value(decl, name, raw_val, None)?
        } else if name.starts_with('@') {
            let mut assigned = if let ValueView::LazyList(list) = raw_val.view() {
                // Mirror the SetLocal `@`-assign arm: an unreifiable lazy list
                // survives assignment as a reify-on-demand LazyList in array
                // context (L2b step 6 — docs/lazy-arrays.md).
                if list.preserve_lazy_on_array_assign() {
                    self.lazy_array_value(&list, name)
                } else {
                    let forced = self.force_lazy_list_vm(&list)?;
                    Value::real_array(self.decay_nil_vec_elements(forced))
                }
            } else if let Some(elements) = {
                let decl = self.local_store_decl(code, idx);
                let current = self.locals[idx].clone();
                self.native_array_buffer_elements(decl, name, &current, &raw_val)
            } {
                elements
            } else if let Some(decomposed) = self.decomposed_instance_for(name, &raw_val)? {
                // `(@d = @a)` on an already-declared local, in value position:
                // the third store that needs the one decomposition rule.
                decomposed
            } else if crate::vm::vm_var_assign_nil_decay::is_destructure_staging_temp(name) {
                runtime::utils::coerce_to_staging_array(raw_val)
            } else {
                crate::vm::vm_var_assign_ops::array_for_target(&self.locals[idx], raw_val)?
            };
            // An `@` (list-)assignment resets Nil elements to the target
            // container's own default (ADR-0049 slice 3: see the SetLocal
            // sibling in `vm_var_assign_set_local.rs` for the full rationale).
            // This AssignExpr form is never a bind, so no `!is_bind` guard is
            // needed here.
            assigned = self.decay_nil_elements_for_var_assign(name, assigned)?;
            // ADR-0040 slice 2: see the SetLocal sibling — covers the arms
            // that bypass `coerce_to_array` (here, the reified-LazyList
            // gather).
            assigned =
                crate::vm::vm_var_assign_nil_decay::itemize_elements_for_var_assign(name, assigned);
            // The Proxy half of the same boundary — see the SetLocal sibling.
            assigned = self.fetch_proxy_container_elements(assigned)?;
            let class_name = match self.locals[idx].view() {
                ValueView::Instance { class_name, .. } => Some(class_name),
                ValueView::Package(class_name) => Some(class_name),
                _ => None,
            };
            if let Some(class_name) = class_name {
                let class = class_name.resolve();
                if crate::runtime::utils::is_blob_like_class(&class) && !class.starts_with("utf") {
                    return Err(RuntimeError::assignment_ro(None));
                }
                if crate::runtime::utils::is_buf_like_class(&class) {
                    let items = runtime::value_to_list(&assigned)
                        .into_iter()
                        .map(|v| Value::int(runtime::to_int(&v)))
                        .collect::<Vec<_>>();
                    assigned = self.try_compiled_method_or_interpret(
                        Value::package(class_name),
                        "new",
                        items,
                    )?;
                }
            }
            // Preserve a shaped (fixed-dimension) LHS across an expression-context
            // reassignment (`is (@arr = ()), ...`), mirroring the statement-form
            // `SetLocal` path: a fixed-dimension array refills to its dimension
            // instead of shrinking. The local slot and the env copy can diverge
            // (the `env_dirty` dual store), so consult whichever currently holds a
            // shaped value.
            // Both stores are read THROUGH a shared `ContainerRef` cell: a
            // `$scalar = @arr` share or an rw/`\(...)` argument capture replaces
            // the slot with the cell, and a bare `shaped_array_shape` on the cell
            // answers `None` (see the `SetLocal` sibling for the repro).
            let lhs_shape = self.locals[idx]
                .with_deref(crate::runtime::utils::shaped_array_shape)
                .or_else(|| {
                    self.get_env_with_main_alias(name)
                        .as_ref()
                        .and_then(|v| v.with_deref(crate::runtime::utils::shaped_array_shape))
                });
            let current = match &lhs_shape {
                Some(_)
                    if self.locals[idx]
                        .with_deref(crate::runtime::utils::shaped_array_shape)
                        .is_none() =>
                {
                    self.get_env_with_main_alias(name)
                }
                _ => Some(self.locals[idx].clone()),
            };
            if let Some(copied) = self.assign_from_shaped(current.as_ref(), &assigned)? {
                assigned = copied;
            } else if let Some(current) = &current
                && let Some(refilled) = self.refill_shaped_array(current, &assigned)?
            {
                assigned = refilled;
            }
            assigned
        } else {
            Self::itemize_scalar_store(name, raw_val)
        };
        if val.is_nil()
            && let Some(reset) = {
                let name = name.clone();
                self.self_attr_container_reset(&name)
            }
        {
            val = reset;
        } else if val.is_nil()
            && let Some(decayed) = self.sigilless_alias_nil_decay(code, idx)
        {
            // A sigilless alias of another variable: the Nil decays against
            // that variable's container, not this name (#11110).
            val = decayed;
        } else if val.is_nil()
            && let Some(def) = self.var_default(name)
        {
            val = def.clone();
        } else if val.is_nil()
            && !name.starts_with(['@', '%', '&'])
            // A scalar attribute bound to a `:D` container cannot reset to the
            // container's type object: the `Nil` is refused below.
            && !(name.len() > 1
                && name.starts_with(['!', '.'])
                && self
                    .self_attr_bound_cell_constraint(name)
                    .is_some_and(|tc| self.constraint_refuses_nil(&tc)))
            && let Some(def) = crate::vm::vm_helpers::container_cell_default(&self.locals[idx])
        {
            // An alias of another container: its default, carried on the cell,
            // is what the Nil decays to (#9831).
            val = def;
        } else if val.is_nil()
            && let Some(default) = self.missing_element_nil(&self.locals[idx].clone())?
        {
            val = default;
        }
        if name.starts_with('@') || name.starts_with('%') {
            let decl = self.local_store_decl(code, idx);
            val = self.coerce_typed_container_assignment(decl, name, val, false)?;
            // An attribute twigil's element type lives in the class registry,
            // which the name-keyed coercion above cannot see.
            let name = name.clone();
            val = self.apply_attr_container_element_type(&name, val, false)?;
            val = self.untyped_container_assign_value(&name, None, val);
        }
        // Expression-context counterpart of the `SetLocal` attribute check: a
        // scalar attribute's declared type comes from the class registry, not
        // from the name-keyed constraint map (see `scalar_attr_type_constraint`).
        let attr_constraint = self
            .scalar_attr_store_constraint(name, None)
            .or_else(|| self.self_attr_bound_cell_constraint(name))
            .filter(|tc| !val.is_nil() || self.constraint_checks_nil(tc));
        if let Some(constraint) = self
            .slot_type_constraint(code, idx, name, code.local_sym(idx))
            .or(attr_constraint)
            // An alias of a typed container has no type of its own: the Nil
            // resets that container.
            .or_else(|| {
                (val.is_nil() && !name.starts_with(['!', '.', '&']))
                    .then(|| Self::held_cell_type(&self.locals[idx]))
                    .flatten()
            })
            && !name.starts_with('%')
            && !name.starts_with('@')
        {
            // A native variable takes the native value an object boxes.
            if let Some(held) = self.types.native_value_in_object(&constraint, &val) {
                val = held;
            }
            // A native slot holds no type object to reset to.
            if !self.vardecl_context().get()
                && let Some(refused) = self.types.native_store_unbox_refusal(&constraint, &val)
            {
                return Err(refused);
            }
            if val.is_nil() {
                // Assigning Nil to a typed variable resets it to the type object
                let nominal = loan_env!(self, nominal_type_object_name_for_constraint(&constraint));
                let reset_value = Value::package(Symbol::intern(&nominal));
                // ... which a `:D` constraint cannot hold.
                if self.constraint_refuses_nil(&constraint) {
                    return Err(self.type_check_assignment_failure(
                        name,
                        &constraint,
                        &reset_value,
                    ));
                }
                val = reset_value;
            } else if let Some(refused) = self.types.native_store_unbox_refusal(&constraint, &val) {
                return Err(refused);
            } else if !self.declared_type_accepts(&constraint, &val)? {
                return Err(self.type_check_assignment_failure(name, &constraint, &val));
            }
            if !matches!(val.view(), ValueView::Nil | ValueView::Package(_)) {
                val = self.coerced_item(&constraint, val)?;
            }
            // Wrap native integer values / truncate native num32 values on
            // assignment, matching the statement-form `SetLocal` path
            // (`vm_var_assign_set_local.rs`). This expression-context path
            // (`my $x = EXPR` used as a call argument, e.g.
            // `nqp::iseq_n($_, (my num32 $num32 = $_))`) previously skipped
            // this call entirely, so an inline `my num32 $x = ...`
            // declaration never actually narrowed to float32 precision —
            // exactly the shape `CBOR::Simple`'s float encoder uses to decide
            // whether a `Num` safely round-trips through a 4-byte CBOR float.
            val = Self::wrap_native_int_by_constraint(&constraint, val)?;
        } else {
            // Untyped scalar: assigning Nil resets it to the default type
            // object Any (the reset guard is a no-op for `@`/`%` containers).
            val = self.reset_nil_untyped_scalar(name, val);
        }
        if !name.starts_with('@') && !name.starts_with('%') && !name.starts_with('&') {
            self.check_scalar_attr_where_on_assign(name, &val)?;
        }
        // A sigilless-readonly binding can only exist once the program created a
        // `__mutsu_sigilless_*` key, so skip the probe (and its two `format!`s)
        // entirely otherwise — this runs on every expression-context assignment.
        if crate::env::closure_meta_keys_possible()
            && let Some(readonly_sym) = code.readonly_sym(idx)
            && let Some(alias_sym) = code.alias_sym(idx)
            && matches!(
                self.env().get_sym(readonly_sym).map(Value::view),
                Some(ValueView::Bool(true))
            )
            && !matches!(
                self.env().get_sym(alias_sym).map(Value::view),
                Some(ValueView::Str(_))
            )
        {
            return Err(RuntimeError::assignment_ro(None));
        }
        if !name.starts_with('@') && !name.starts_with('%') && !name.starts_with('&') {
            loan_env!(self, reset_atomic_var_key(name));
        }
        // Apply the variable's declared element/key type to the container value
        // before it is stored, so the embedded `HashData` metadata (or array
        // side-table entry) is carried by every copy below.
        if (name.starts_with('@') || name.starts_with('%'))
            && let Some(value_type) =
                self.slot_type_constraint(code, idx, name, code.local_sym(idx))
        {
            let info = crate::runtime::ContainerTypeInfo {
                declared_type: if name.starts_with('@')
                    && crate::runtime::native_types::is_native_array_element_type(&value_type)
                {
                    Some(format!("array[{value_type}]"))
                } else {
                    None
                },
                value_type,
                key_type: if name.starts_with('%') {
                    self.slot_hash_key_constraint(code, idx, name, code.local_sym(idx))
                } else {
                    None
                },
            };
            val = self.tag_container_metadata(val, info);
        }
        // Write through a `ContainerRef` slot (e.g. a raw `\target` bound to a
        // multi-dim subscript lvalue, or a `:=`-bound scalar) so an
        // expression-context assignment mutates the shared cell rather than
        // detaching the alias. Mirrors the statement-form `SetLocal` path and
        // the simple-local fast path above. A `=`-array-shared scalar reassigned
        // as a whole still REPLACES the slot (raku value semantics).
        let mut replaces_value_share = false;
        if let ValueView::ContainerRef(arc) = self.locals[idx].view() {
            // Restrict to scalar (sigilless `\target` / `$`) names: `@`/`%` vars
            // keep their existing whole-reassignment semantics here.
            let scalar = !name.starts_with('@') && !name.starts_with('%');
            if scalar && self.is_value_share_slot(name, Some(&self.locals[idx])) {
                // The share ends here: drop the marker, as the statement-form
                // `SetLocal` does, so the env mirror below is replaced too.
                self.clear_array_share_marker(name);
                replaces_value_share = true;
            } else if scalar {
                let arc = arc.clone();
                let val = self.coerce_container_cell_store(&arc, val)?;
                Value::store_through_cell(&arc, &val);
                self.flush_local_to_env(code, idx);
                self.stack.push(val);
                return Ok(());
            }
        }
        // A captured `@`/`%` lexical (a named sub or closure closes over it)
        // lives in a shared `ContainerRef` cell: store THROUGH the cell, as the
        // statement-form `SetLocal` does, instead of replacing the slot, which
        // detached the variable from the capture (`my $t = (@s = ()); ps()`
        // pushed onto a container the mainline no longer saw).
        if (name.starts_with('@') || name.starts_with('%'))
            && let ValueView::ContainerRef(arc) = self.locals[idx].view()
        {
            let arc = arc.clone();
            let name = name.clone();
            let old = arc.lock().unwrap_or_else(|e| e.into_inner()).clone();
            let decl = self.local_store_decl(code, idx);
            let written = if name.starts_with('%') {
                self.hash_container_writethrough_value(decl, &name, val, &old)?
            } else {
                self.array_container_writethrough_value(decl, &name, val, &old)?
            };
            let written = self.coerce_container_cell_store(&arc, written)?;
            crate::vm::vm_var_assign_ops::cell_store_preserving_container_identity(
                &name, &arc, &written,
            );
            self.flush_local_to_env(code, idx);
            self.stack
                .push(crate::vm::vm_var_assign_ops::stored_aggregate(
                    &arc, written,
                ));
            return Ok(());
        }
        // Container identity + Raku `=` copy semantics, mirroring the
        // statement-form SetLocal: when the slot already holds a same-kind
        // container, copy the new contents into the EXISTING backing `Gc` so
        // aliases observe the reassignment; otherwise the var must own a
        // DISTINCT container, so detach from the RHS's backing `Gc`. Without
        // this, an expression-position `@ch = @!ahead` adopted the RHS `Gc`
        // and a later `@ch.append` leaked into the attribute (Text::CSV
        // `@!ahead` corruption after a skip_empty_rows recursion).
        if name.starts_with('@') || name.starts_with('%') {
            let old = self.locals[idx].clone();
            let replacement = match (old.view(), val.view()) {
                (ValueView::Array(old_gc, _), ValueView::Array(new_gc, kind)) => {
                    if crate::gc::Gc::ptr_eq(&old_gc, &new_gc) {
                        None
                    } else {
                        let (old_gc, new_gc) = (old_gc.clone(), new_gc.clone());
                        Some(crate::vm::vm_var_assign_ops::array_inplace_reassign(
                            &old_gc, &new_gc, kind,
                        ))
                    }
                }
                (ValueView::Hash(old_gc), ValueView::Hash(new_gc)) => {
                    if crate::gc::Gc::ptr_eq(&old_gc, &new_gc) {
                        None
                    } else {
                        let (old_gc, new_gc) = (old_gc.clone(), new_gc.clone());
                        Some(crate::vm::vm_var_assign_ops::hash_inplace_reassign(
                            &old_gc, &new_gc,
                        ))
                    }
                }
                _ => Some(crate::vm::vm_var_assign_ops::detach_shared_container(
                    val.clone(),
                )),
            };
            if let Some(v) = replacement {
                val = v;
            }
        }
        self.locals[idx] = val.clone();
        if replaces_value_share {
            // The env entry is the SHARED cell; a by-name write would store
            // through it into the source (`my $x = %h; ($x, $y) = 7, 8`
            // clobbered `%h`). Replace the entry outright instead.
            self.env_mut().insert(name.to_string(), val.clone());
        }
        self.mirror_bound_slot(code, idx, name, val.clone());
        if crate::env::closure_meta_keys_possible()
            && let Some(alias_name) = code
                .alias_sym(idx)
                .and_then(|sym| self.env().get_sym(sym))
                .and_then(|v| {
                    if let ValueView::Str(name) = v.view() {
                        Some(name.to_string())
                    } else {
                        None
                    }
                })
        {
            self.check_sigilless_alias_target_constraint(&alias_name, &val)?;
            self.update_local_if_exists(code, &alias_name, &val);
            self.env_mut().insert(alias_name.clone(), val.clone());
            // Slice F: a sigilless param (`\target`) aliases a caller variable;
            // the env write above is the only thing that reaches it. Record the
            // alias target so the call-site drain writes it through to the
            // caller's local slot (no-op if it is not a caller local).
            self.coherence.pending_rw_writeback_sources.push(alias_name);
        }
        if let Some(attr) = name.strip_prefix('.') {
            self.env_mut().insert(format!("!{}", attr), val.clone());
        } else if let Some(attr) = name.strip_prefix('!') {
            self.env_mut().insert(format!(".{}", attr), val.clone());
        }
        self.stack
            .push(crate::vm::vm_run_loop::itemize_scalar_assign_result(
                name, val,
            ));
        Ok(())
    }

    pub(super) fn add_visible_routines_to_pseudo_stash(&mut self, entries: &mut ValueMap) {
        // A pseudo-stash lists every visible routine (ADR-21203).
        self.materialize_all_pending();
        let packages = self.bare_name_packages();
        // The pad this stash represents belongs to ONE compunit, and the
        // registry is shared across all of them. A routine declared in another
        // file therefore only belongs here if this scope can actually see it by
        // name — i.e. it was imported (an `&name` env binding) or it is a
        // builtin/prelude routine with no declaring file of its own.
        //
        // Without the check, a module's `sub EXPORT` (which runs with the
        // module as `current_unit`) saw the IMPORTING script's own file-scope
        // subs in its `UNIT::`, exported them straight back, and the script's
        // next `sub` declaration was rejected as a redeclaration of itself.
        let anchor = self.current_unit;
        let names: std::collections::HashSet<String> = {
            let registry = self.types.routines();
            registry
                .functions
                .iter_all()
                .filter_map(|(key, def)| {
                    let key = key.resolve();
                    let name = packages.iter().find_map(|package| {
                        let prefix = format!("{package}::");
                        let rest = key.strip_prefix(&prefix)?;
                        // Strip the arity suffix, not the first `/`: an operator
                        // name can carry a `/` of its own, and splitting there
                        // listed `infix:</>` in the pseudo-stash as `infix:<`.
                        let name =
                            crate::runtime::dispatch_resolve::function_key_strip_arity_suffix(rest);
                        (!name.is_empty() && !crate::qualified::is_qualified(Symbol::intern(name)))
                            .then(|| name.to_string())
                    })?;
                    let declared_here = def.source_file.is_none()
                        || self.io.unit_of_declaring_file(def.source_file.as_deref()) == anchor;
                    let imported_here = packages
                        .iter()
                        .any(|package| self.module.imported_routine_alias(package, &name));
                    (declared_here
                        || imported_here
                        || self.env().get(&format!("&{name}")).is_some())
                    .then_some(name)
                })
                .collect()
        };
        for name in names {
            let value = self.resolve_code_var(&name);
            if !value.is_nil() {
                entries.entry(format!("&{name}")).or_insert(value);
            }
        }
        // The registry walk above only reaches routines registered under a
        // bare-name *package*, i.e. `our`/package subs. A `my sub` (or a plain
        // `sub` at file scope, which is lexical too) is secluded out of the
        // registry into the per-compunit table instead, so it needs its own
        // enumeration — see `runtime/unit_private_routines.rs`.
        //
        // Without this, `MY::`/`UNIT::` answered a module's own lexical subs at
        // its file scope (they are locals of that frame) but NOT from inside a
        // routine of that module — which is precisely where `sub EXPORT` reads
        // them, so the standard `UNIT::.grep: { .key.starts-with('&') }`
        // idiom exported nothing at all (String::Utils, Array::Sorted::Util,
        // and every other module that exports by enumerating its own unit).
        for (name, def) in self.visible_unit_private_routines() {
            let value = self.sub_value_from_function_def((*def).clone());
            if !value.is_nil() {
                entries
                    .entry(format!("&{}", name.resolve()))
                    .or_insert(value);
            }
        }
        // What the unit's own top-level `use`s bound in their lexical import
        // sets has no registry alias to find (ADR-8751).
        for (name, value) in self.unit_lexical_import_routines() {
            entries
                .entry(format!("&{}", name.resolve()))
                .or_insert(value);
        }
    }

    /// Add a sigil prefix to a variable name for display in pseudo-stash.
    /// Names starting with @, %, & already have sigils. Others get $ prefix.
    /// Build the `OUR::` pseudo-stash scoped to the current package. `OUR::` is
    /// the current package's own stash: at file scope (`current_package ==
    /// GLOBAL`) the GLOBAL package, inside `package A {}` the `A` package. So it
    /// exposes that package's `our` variables AND its sub-packages/classes (the
    /// latter lets `::('OUR')::('A')::('$x')` indirect through a nested package),
    /// while a GLOBAL `our` stays invisible from a nested package's `OUR::.{}`
    /// and vice versa (roast pseudo-6c OUR block). Built on `package_stash_value`
    /// (which already scopes members by package) with the current package's
    /// scoped `our` variables overlaid so a var stored only in the `our` store
    /// (not mirrored in env) is still present.
    pub(crate) fn our_pseudo_stash(&mut self) -> Value {
        let cur = self.our_stash_package();
        loan_env!(self, package_stash_value(cur.as_str()))
    }

    pub(crate) fn add_sigil_prefix(name: &str) -> String {
        if let Some(term) = crate::runtime::term_names::term_spelling(name) {
            // A sigil-less constant's term-namespace key (#9962) is displayed
            // as the term it spells.
            term.to_string()
        } else if name.starts_with('$')
            || name.starts_with('@')
            || name.starts_with('%')
            || name.starts_with('&')
        {
            name.to_string()
        } else if name.starts_with('*') || name.starts_with('?') || name.starts_with('!') {
            // Twigil variables like *CWD → $*CWD
            format!("${}", name)
        } else if name.chars().next().is_some_and(|c| c.is_uppercase()) {
            // Type names, package names — no sigil
            name.to_string()
        } else {
            format!("${}", name)
        }
    }

    /// Execute HyperSlice opcode: recursively iterate a hash.
    pub(super) fn exec_hyper_slice_op(&mut self, adverb: u8) -> Result<(), RuntimeError> {
        use crate::ast::HyperSliceAdverb;

        let target = self.stack.pop().unwrap();
        let adverb = match adverb {
            0 => HyperSliceAdverb::Kv,
            1 => HyperSliceAdverb::K,
            2 => HyperSliceAdverb::V,
            3 => HyperSliceAdverb::Tree,
            4 => HyperSliceAdverb::DeepK,
            5 => HyperSliceAdverb::DeepKv,
            _ => HyperSliceAdverb::Kv,
        };

        let hash = match target.view() {
            ValueView::Hash(h) => h.clone(),
            _ => {
                return Err(RuntimeError::new(
                    "Cannot use {**} hyperslice on a non-Hash value".to_string(),
                ));
            }
        };

        let mut result = Vec::new();
        let path: Vec<String> = Vec::new();
        hyperslice_recurse(&hash, &path, adverb, &mut result);
        self.stack.push(Value::seq(result));
        Ok(())
    }

    /// Wrap an integer value to fit within a native integer type's range.
    /// Wrap `val` for storage into the native-integer array named by `var_name`
    /// (e.g. `-1` -> `255` for a `uint8` array). Returns the value unchanged when
    /// the variable is not a native integer array or wrapping does not apply.
    pub(crate) fn wrap_native_int_for_var(
        &mut self,
        decl: StoreDecl<'_>,
        var_name: &str,
        val: Value,
    ) -> Result<Value, RuntimeError> {
        if let Some(constraint) = self.decl_type_constraint(decl, var_name)
            && (crate::runtime::native_types::is_native_int_type(&constraint)
                || constraint == "num32")
        {
            return Self::wrap_native_int_by_constraint(&constraint, val);
        }
        Ok(val)
    }

    /// For non-native constraints or non-integer values, returns the value unchanged.
    pub(crate) fn wrap_native_int_by_constraint(
        constraint: &str,
        val: Value,
    ) -> Result<Value, RuntimeError> {
        use crate::runtime::native_types;
        use num_traits::ToPrimitive;

        let (base, _) = crate::runtime::types::strip_type_smiley(constraint);
        // A native `num32` scalar truncates to IEEE-754 single precision on
        // every store, immediately — `my num32 $x = 1.1` loses precision at
        // the assignment itself, not just later when something coerces it.
        // This matters beyond display: `CBOR::Simple`'s float encoder decides
        // "can this Num shrink to a 4-byte CBOR float?" by writing into a
        // `num32` temporary and checking `$_ == $num32` for a lossless
        // round-trip. Without truncation here that check was always true
        // (mutsu stored the value at full f64 width, untouched), so every
        // double got wrongly encoded as a 4-byte float — corrupting the
        // output for any value not exactly representable in float32 (e.g.
        // `-4.1e0`, `1e300`). `num64` needs no truncation: it is already
        // mutsu's native `Num` storage width.
        if base == "num32" {
            return Ok(match val.view() {
                ValueView::Num(f) => Value::num(f as f32 as f64),
                _ => val,
            });
        }
        if !native_types::is_native_int_type(base) {
            return Ok(val);
        }
        // Bool `does Int`: unbox it to its integer value (True=1, False=0) when
        // stored in a native int slot, matching raku (`my int $x = 3 >= 2` → 1).
        let val = crate::native_values::unbox_enum_to_native_int(val);
        // Full-width signed native types don't wrap — they should throw on overflow.
        if matches!(base, "int" | "int64") {
            if let ValueView::BigInt(n) = val.view() {
                let bits = n.bits();
                return Err(crate::value::RuntimeError::cannot_unbox_bigint(bits));
            }
            return Ok(val);
        }
        // Full-width unsigned native types: BigInt values that fit in u64 are valid,
        // negative Int values need wrapping (like C unsigned semantics).
        if matches!(base, "uint" | "uint64") {
            if let ValueView::BigInt(n) = val.view() {
                if n.to_u64().is_some() {
                    return Ok(val);
                }
                if n.sign() == num_bigint::Sign::Minus {
                    return Err(RuntimeError::cannot_unbox_negative_bigint());
                }
                let bits = n.bits();
                return Err(crate::value::RuntimeError::cannot_unbox_bigint(bits));
            }
            // An Int with negative value needs wrapping to unsigned range
            if let ValueView::Int(n) = val.view()
                && n < 0
            {
                return Ok(crate::native_values::wrap_native_int_value(base, n).unwrap_or(val));
            }
            return Ok(val);
        }
        let big_val = match val.view() {
            // The common case, machine arithmetic and no allocation: in range
            // is the identity, out of range wraps.
            ValueView::Int(n) => {
                return Ok(crate::native_values::wrap_native_int_value(base, n).unwrap_or(val));
            }
            // The value is unboxed at full width before the store narrows it.
            ValueView::BigInt(n) => {
                if base.starts_with('u') || matches!(base, "byte" | "size_t") {
                    if n.sign() == num_bigint::Sign::Minus {
                        return Err(RuntimeError::cannot_unbox_negative_bigint());
                    }
                    if n.to_u64().is_none() {
                        return Err(RuntimeError::cannot_unbox_bigint(n.bits()));
                    }
                } else if n.to_i64().is_none() {
                    return Err(RuntimeError::cannot_unbox_bigint(n.bits()));
                }
                (**n).clone()
            }
            _ => return Ok(val),
        };
        if native_types::is_in_native_range(base, &big_val) {
            return Ok(val);
        }
        let wrapped = native_types::wrap_native_int(base, &big_val);
        Ok(wrapped
            .to_i64()
            .map(Value::int)
            .unwrap_or_else(|| Value::bigint(wrapped)))
    }

    /// Lazily convert pending alias bind names (from closure `:=` bindings)
    /// into local_bind_pairs now that we have access to the outer code.
    pub(crate) fn resolve_pending_alias_binds(&mut self, code: &CompiledCode) {
        if self.coherence.pending_alias_bind_names.is_empty() {
            return;
        }
        let pending = std::mem::take(&mut self.coherence.pending_alias_bind_names);
        for (target_name, source_name) in pending {
            if let Some(target_idx) = code.locals.iter().position(|n| n == &target_name)
                && let Some(source_idx) = code.locals.iter().position(|n| n == &source_name)
                && source_idx != target_idx
            {
                // Add bidirectional bind pairs: source->target AND target->source.
                // This ensures writes to either variable propagate to the other.
                if !self.local_bind_pairs.contains(&(source_idx, target_idx)) {
                    self.local_bind_pairs.push((source_idx, target_idx));
                }
                if !self.local_bind_pairs.contains(&(target_idx, source_idx)) {
                    self.local_bind_pairs.push((target_idx, source_idx));
                }
                // Sync the target local from the source local or env so the
                // initial value is correct (the closure may have set the
                // target via SetGlobal but locals are stale from the frame
                // restore).
                let source_val = if let Some(v) = self.env().get(&source_name) {
                    v.clone()
                } else {
                    self.locals[source_idx].clone()
                };
                self.locals[target_idx] = source_val;
            }
        }
    }

    /// `%h = ...` / `@a = ...` where the slot currently holds a *tied* instance
    /// (`my %h is Foo`, Foo `does Associative`/`Positional` with a user `STORE`):
    /// route the assignment through the class's `STORE` and keep the same
    /// instance bound, instead of replacing the slot with a plain Hash/Array.
    /// Returns `Some(())` when it handled the assignment, `None` to fall through
    /// to the ordinary store. The RHS assignment result (the tied instance) is
    /// left on the stack.
    pub(super) fn maybe_tied_store_reassign(
        &mut self,
        code: &CompiledCode,
        idx: usize,
    ) -> Result<Option<()>, RuntimeError> {
        let name = &code.locals[idx];
        let checked_sigilless = self.sigilless_store_context().get();
        if !(name.starts_with('%')
            || name.starts_with('@')
            || self.take_pending_sigilless_slot(code, idx, name))
        {
            return Ok(None);
        }
        // An `@`/`%` attribute (`@!r = ...` in a `TWEAK`) whose slot and
        // attribute cell (the store of record) both hold a plain Array/Hash is
        // neither tied nor mixed: the probes below (two by-name env walks)
        // could find nothing. Same fast-out as `maybe_tied_store_reassign_named`.
        if !checked_sigilless
            && crate::vm::vm_var_assign_computed_attr::is_array_hash_attr_twigil(name)
            && is_plain_aggregate(&self.locals[idx])
            && self
                .read_self_attr_cell(name)
                .is_some_and(|v| is_plain_aggregate(&v))
        {
            return Ok(None);
        }
        let name = name.to_string();
        // A read-only sigilless name bound to a mutable Array/Hash, which
        // `CheckReadOnly` let through: the preceding `SigillessAggregateStore`
        // already stored into it, so the assignment is complete (see
        // `vm_sigilless_aggregate_store`).
        if checked_sigilless && Self::sigilless_store_goes_into(&self.locals[idx].deref_container())
        {
            return Ok(Some(()));
        }
        if self
            .maybe_mixin_container_store(Some(idx), &name)?
            .is_some()
        {
            return Ok(Some(()));
        }
        // The tied instance normally lives in the local slot, but when this store
        // runs inside a block invoked by another sub (`runit({ %h = "a" })`, or a
        // `throws-like { %h = ... }` block) the hash is a captured lexical held in
        // `env`, not `self.locals[idx]`. Resolve the instance from either place and
        // remember where it came from so the bound result is written back there.
        let (raw, from_local) = match self.locals[idx].clone() {
            v if is_tie_bindable(&v)
                || crate::vm::vm_var_bind_container::array_quanthash_type(&name, &v).is_some() =>
            {
                (v, true)
            }
            _ => match self.tied_candidate_outside_slot(&name) {
                Some(v) => (v, false),
                None => return Ok(None),
            },
        };
        // The tie may be held inside a capture cell (see
        // `tied_instance_type_name`); dispatch on the instance, publish through
        // the cell.
        let instance = raw.deref_container();
        if crate::vm::vm_var_bind_container::array_quanthash_type(&name, &instance).is_none()
            && !self.instance_is_tied(&instance)
        {
            return Ok(None);
        }
        let bound = self.tied_store_dispatch(&name, instance)?;
        let slot = from_local.then_some(idx);
        if self.publish_tied_bound(slot, &name, &bound) {
            self.write_self_attr_cell(&name, bound.clone());
            self.stack.push(bound);
            return Ok(Some(()));
        }
        if from_local {
            self.locals[idx] = bound.clone();
        }
        self.set_env_with_main_alias(&name, bound.clone());
        self.write_self_attr_cell(&name, bound.clone());
        self.stack.push(bound);
        Ok(Some(()))
    }

    /// A tie candidate for `name` that does not live in the local slot: either
    /// `env` (a captured lexical / global) or — for an attribute twigil
    /// (`%!C = ...`) — `self`'s attribute cell, which is the store of record.
    ///
    /// The cell fallback is load-bearing: an attribute's local slot is only
    /// seeded by a *read*, so `%!C = ...` with no prior read of `%!C` sees an
    /// empty slot and would clobber the tie with a plain Hash. That made the
    /// bug look intermittent — inserting any read of `%!C` before the
    /// assignment made it disappear.
    fn tied_candidate_outside_slot(&mut self, name: &str) -> Option<Value> {
        if let Some(v) = self.get_env_with_main_alias(name)
            && (is_tie_bindable(&v)
                || crate::vm::vm_var_bind_container::array_quanthash_type(name, &v).is_some())
        {
            return Some(v);
        }
        if name.starts_with('\\') {
            return self.term_of_left_scope(name).filter(is_tie_bindable);
        }
        self.read_self_attr_cell(name).filter(|v| {
            is_tie_bindable(v)
                || crate::vm::vm_var_bind_container::array_quanthash_type(name, v).is_some()
        })
    }

    /// The `env`-named twin of `maybe_tied_store_reassign`: `%h = ...` where the
    /// tied instance lives only in `env` (a global or captured lexical, reached
    /// via `AssignExpr(name_idx)` rather than a local-slot store). Routes through
    /// the class's `STORE` and leaves the bound instance on the stack.
    pub(super) fn maybe_tied_store_reassign_named(
        &mut self,
        name: &str,
        attr_site: Option<&GlobalAttrSite<'_>>,
    ) -> Result<Option<()>, RuntimeError> {
        let checked_sigilless = self.sigilless_store_context().get();
        if !(name.starts_with('%') || name.starts_with('@') || self.take_pending_sigilless(name)) {
            return Ok(None);
        }
        // An `@`/`%` attribute (`%!children = ...`) lives in `self`'s attribute
        // cell, the store of record (see `tied_candidate_outside_slot`): a plain
        // Hash/Array there is neither tied nor mixed, which is all the probes
        // below could find, so they (two by-name env walks) are skipped.
        if !checked_sigilless
            && crate::vm::vm_var_assign_computed_attr::is_array_hash_attr_twigil(name)
            && match attr_site {
                Some(at) => self.global_attr_site_cell(at, name),
                None => self.read_self_attr_cell(name),
            }
            .is_some_and(|v| is_plain_aggregate(&v))
        {
            return Ok(None);
        }
        if checked_sigilless
            && self
                .get_env_with_main_alias(name)
                .or_else(|| self.term_of_left_scope(name))
                .is_some_and(|v| Self::sigilless_store_goes_into(&v.deref_container()))
        {
            return Ok(Some(()));
        }
        if self.maybe_mixin_container_store(None, name)?.is_some() {
            return Ok(Some(()));
        }
        let Some(raw) = self.tied_candidate_outside_slot(name) else {
            return Ok(None);
        };
        let instance = raw.deref_container();
        if crate::vm::vm_var_bind_container::array_quanthash_type(name, &instance).is_none()
            && !self.instance_is_tied(&instance)
        {
            return Ok(None);
        }
        let bound = self.tied_store_dispatch(name, instance)?;
        if !self.publish_tied_bound(None, name, &bound) {
            self.set_env_with_main_alias(name, bound.clone());
        }
        self.write_self_attr_cell(name, bound.clone());
        self.stack.push(bound);
        Ok(Some(()))
    }

    /// True when `instance` is a tied container: a user `STORE` method (the
    /// custom-container protocol), or a native `Array`/`Hash`/`Map` subclass
    /// whose storage delegation supplies `STORE`.
    ///
    /// Every caller has already established that the assignment target is an
    /// `@`/`%` variable currently *holding an instance* — i.e. the declaration
    /// already tied it. A user `STORE` is therefore sufficient on its own; the
    /// composed `Associative`/`Positional` role is not additionally required,
    /// because the sigil already supplies those semantics (raku ties an `@`/`%`
    /// variable to any class named by `is`). Demanding the role made
    /// `my @a is DNA = 'x'; @a = 'y'` silently bypass `DNA::STORE` and clobber
    /// the tie with a plain Array.
    pub(crate) fn instance_is_tied(&mut self, instance: &Value) -> bool {
        let Some(class_name) = Self::tied_instance_type_name(instance) else {
            return false;
        };
        let cn = class_name.as_str();
        // A native-inheritance `is Hash`/`is Map` subclass ties through the
        // native storage-delegation `STORE` (`vm_hash_subclass_delegate.rs`),
        // not a user-declared `STORE` method — mirrors the same native-MRO
        // carve-out the `%`-sigil declaration-time tie gate
        // (`vm_var_trait_ops.rs`) uses. Without this, a LATER `%h = ...`
        // reassignment on an `is Hash` subclass instance fell through to the
        // plain-Hash coercion, clobbering the instance's class identity even
        // though the declaration itself tied it correctly. An `is Array`
        // subclass is the same: `@a = ...` stores into the instance (#23265).
        let native_subclass = self
            .types
            .mro_readonly(cn)
            .iter()
            .any(|n| Self::is_associative_base(n) || n == "Array");
        native_subclass
            || self.quanthash_base_kind(cn).is_some()
            || self.has_user_method_including_role(cn, "STORE")
    }

    /// The type name behind a candidate tied container. A tie declared with a
    /// *role* (`my %h is TypeConverter`, `has %.C is TypeConverter`) puns the
    /// role, and a punned role is a `Mixin` wrapping the instance — so matching
    /// `Instance` alone would silently skip every role-typed tie.
    ///
    /// A `ContainerRef` is looked through as well. Since the by-name `is <Type>`
    /// capture-cell exclusion was dropped, an `is <Type>` declaration's value
    /// lives INSIDE a shared cell, so matching `Instance`/`Mixin` alone stopped
    /// recognizing a user-defined tied container at all: `my %h is OT; %h = "a"`
    /// fell through to the plain-Hash path and raised mutsu's own
    /// `X::Hash::Store::OddNumber` instead of calling `OT`'s `STORE`. The
    /// consumers converted at the time (`exec_apply_var_trait_op`, the
    /// declaration store's metadata tagging, `coerce_hash_var_value`) cover the
    /// built-in `is SetHash`/`is BagHash`/`is MixHash` coercions; the tie
    /// dispatch is the fourth, and it is the one only a user-defined container
    /// class reaches.
    pub(crate) fn tied_instance_type_name(val: &Value) -> Option<crate::symbol::Symbol> {
        match val.view() {
            ValueView::Instance { class_name, .. } => Some(class_name),
            ValueView::Mixin(inner, _) => Self::tied_instance_type_name(inner),
            ValueView::ContainerRef(cell) => {
                let inner = cell.load();
                Self::tied_instance_type_name(&inner)
            }
            _ => None,
        }
    }

    /// Publish a tied `STORE`'s bound instance for `name`, writing THROUGH the
    /// capture cell whenever one holds the tie rather than replacing it.
    ///
    /// Returns whether it went through a cell. When it did, the caller must NOT
    /// also `set_env_with_main_alias`: the env mirror is that same
    /// `ContainerRef` and already sees the new contents, so overwriting it with
    /// the bare instance would leave env de-celled while the slot stayed celled,
    /// and the two halves would disagree about the variable's identity. Same
    /// contract as `write_var_trait_target`.
    #[must_use]
    fn publish_tied_bound(&mut self, slot: Option<usize>, name: &str, bound: &Value) -> bool {
        let mut through_cell = false;
        if let Some(s) = slot
            && let ValueView::ContainerRef(cell) = self.locals[s].view()
        {
            *cell.lock().unwrap_or_else(|e| e.into_inner()) = bound.clone();
            through_cell = true;
        }
        if let Some(ValueView::ContainerRef(cell)) = self.env().get(name).map(|v| v.view()) {
            *cell.lock().unwrap_or_else(|e| e.into_inner()) = bound.clone();
            through_cell = true;
        }
        through_cell
    }

    /// Whether the sigilless name `name` is bound to an object that is its own
    /// container through a user `STORE` (`my \foo = FixedInt.new`). Rakudo's
    /// assignment falls back to `.STORE` on a non-`Scalar` target, so such a
    /// name is assignable even though the name itself holds no container.
    pub(super) fn sigilless_value_has_store(&mut self, code: &CompiledCode, name: &str) -> bool {
        // A sigilless loop parameter (`-> \x`) is bound by name in `env`, while
        // an enclosing `my $x` owns the code's local slot `x`: both answers are
        // probed so the scalar's slot cannot hide the parameter (#11361).
        let local = code
            .locals
            .iter()
            .position(|l| l == name)
            .and_then(|idx| self.locals.get(idx).cloned());
        let has_store = |this: &mut Self, v: Value| {
            let v = v.deref_container();
            Self::sigilless_store_goes_into(&v) || this.instance_is_tied(&v)
        };
        if local.is_some_and(|v| has_store(self, v)) {
            return true;
        }
        self.get_env_with_main_alias(name)
            .is_some_and(|v| has_store(self, v))
    }

    /// Consume the `SIGILLESS_STORE` mark `CheckReadOnly` left for this
    /// store, reporting whether it assigns through the bound value.
    ///
    /// The expression form (`say(foo -= 1)`) emits no `CheckReadOnly`, so a
    /// name that still carries the sigilless read-only marker counts too: only
    /// a sigilless binding ever gets that marker, never a `$x`, so a scalar
    /// holding such an object is still assigned as a container.
    /// [`Self::take_pending_sigilless`] for a local slot: the readonly key and
    /// the name's symbol are the slot's pre-interned ones, so a program that
    /// has bound any sigilless name (which arms both probes for every store)
    /// does not intern the name and build the marker key on every assignment
    /// (#15981).
    // Cost: O(1): two flag-word reads when neither the marker key nor a
    // readonly mark exists.
    fn take_pending_sigilless_slot(&mut self, code: &CompiledCode, idx: usize, name: &str) -> bool {
        if self.sigilless_store_context().get() {
            self.sigilless_store_context().set(false);
            return true;
        }
        if self.sigilless_slot_readonly_marked(code, idx) {
            return true;
        }
        !self.lexicals.no_readonly_vars()
            && match code.locals_sym.get(idx).copied() {
                Some(sym) => self.lexicals.readonly_kind_sym(sym),
                None => self.lexicals.readonly_kind(name),
            } == Some(crate::ast::ReadonlyKind::ImmutableValue)
    }

    fn take_pending_sigilless(&mut self, name: &str) -> bool {
        if self.sigilless_store_context().get() {
            self.sigilless_store_context().set(false);
            return true;
        }
        if let Some(is_value) = self.free_term_is_value(name) {
            return is_value;
        }
        // A constant term is marked the same way through the readonly set
        // (`constant term:<$x> = Obj.new`, #9566).
        (crate::env::sigilless_readonly_keys_possible()
            && matches!(
                self.env()
                    .get_sym(crate::runtime::sigilless_readonly_key(name))
                    .map(Value::view),
                Some(ValueView::Bool(true))
            ))
            || self.lexicals.readonly_kind(name) == Some(crate::ast::ReadonlyKind::ImmutableValue)
    }

    /// Pop the RHS and route it through the tied instance's `STORE`, returning
    /// the bound instance (the STORE result if it is itself an instance, else the
    /// original instance).
    fn tied_store_dispatch(&mut self, name: &str, instance: Value) -> Result<Value, RuntimeError> {
        if let Some(error) =
            crate::vm::vm_check_read_only::immutable_associative_assignment(name, &instance)
        {
            return Err(error);
        }
        let rhs = self.stack.pop().unwrap_or(Value::NIL);
        if let Some(constraint) = self.array_quanthash_constraint(name, &instance)
            && let Some(stored) =
                self.typed_quanthash_store(&instance, &[rhs.deref_container()], &constraint)?
        {
            return Ok(instance.store_quanthash_in_place(&stored).unwrap_or(stored));
        }
        // `STORE` gets the right-hand side itself as its one positional
        // argument: a Seq unread, an Array as that Array. The storage of an
        // `is Array` / `is Hash` class copies elements, so it needs them read.
        let mut rhs = rhs.deref_container();
        if !Self::tied_instance_type_name(&instance)
            .is_some_and(|class| self.has_user_method_including_role(class.as_str(), "STORE"))
        {
            rhs = self.reify_seq_for_aggregate_assign(name, rhs)?;
        }
        let stored = self.try_compiled_method_or_interpret(instance.clone(), "STORE", vec![rhs])?;
        Ok(if is_tie_bindable(&stored) {
            stored
        } else {
            instance
        })
    }
}

pub(crate) fn hyperslice_recurse(
    hash: &ValueMap,
    path: &[String],
    adverb: crate::ast::HyperSliceAdverb,
    result: &mut Vec<Value>,
) {
    use crate::ast::HyperSliceAdverb;

    for (key, value) in hash.iter() {
        // An entry whose pair was handed out (`.map({ .value })`) holds a cell.
        let value = &value.deref_container();
        let mut cur_path: Vec<String> = path.to_vec();
        cur_path.push(key.clone());
        // An element something refers to (`.value` in a `.map`) is held by its
        // container.
        let value = &value.deref_container();

        match adverb {
            HyperSliceAdverb::Kv => {
                if let ValueView::Hash(inner) = value.view() {
                    hyperslice_recurse(&inner, &cur_path, adverb, result);
                } else {
                    result.push(Value::str(key.clone()));
                    result.push(value.clone());
                }
            }
            HyperSliceAdverb::K => {
                if let ValueView::Hash(inner) = value.view() {
                    hyperslice_recurse(&inner, &cur_path, adverb, result);
                } else {
                    result.push(Value::str(key.clone()));
                }
            }
            HyperSliceAdverb::V => {
                if let ValueView::Hash(inner) = value.view() {
                    hyperslice_recurse(&inner, &cur_path, adverb, result);
                } else {
                    result.push(value.clone());
                }
            }
            HyperSliceAdverb::Tree => {
                // Tree mode: yield key-value pairs for all entries,
                // including sub-hashes (as their original Hash value)
                result.push(Value::str(key.clone()));
                result.push(value.clone());
                if let ValueView::Hash(inner) = value.view() {
                    hyperslice_recurse(&inner, &cur_path, adverb, result);
                }
            }
            HyperSliceAdverb::DeepK => {
                if let ValueView::Hash(inner) = value.view() {
                    hyperslice_recurse(&inner, &cur_path, adverb, result);
                } else {
                    let key_array: Vec<Value> =
                        cur_path.iter().map(|s| Value::str(s.clone())).collect();
                    result.push(Value::real_array(key_array));
                }
            }
            HyperSliceAdverb::DeepKv => {
                if let ValueView::Hash(inner) = value.view() {
                    hyperslice_recurse(&inner, &cur_path, adverb, result);
                } else {
                    let key_array: Vec<Value> =
                        cur_path.iter().map(|s| Value::str(s.clone())).collect();
                    result.push(Value::real_array(key_array));
                    result.push(value.clone());
                }
            }
        }
    }
}

/// Whether `val` (read through a capture cell) is a plain Hash or Array,
/// with no class or role mixed in.
// Cost: O(1).
fn is_plain_aggregate(val: &Value) -> bool {
    // A node `does` composed roles onto is mixed, not plain (#21224).
    val.with_deref(|v| match v.view() {
        ValueView::Hash(node) => !node.composition.is_composed(),
        ValueView::Array(node, _) => !node.composition.is_composed(),
        _ => false,
    })
}

/// Whether `val` is a value a tie can be bound to: an instance, or the
/// `Mixin` a punned role is represented as.
pub(super) fn is_tie_bindable(val: &Value) -> bool {
    crate::runtime::Interpreter::tied_instance_type_name(val).is_some()
}
