//! Building the Pairs of a call site's out-of-band named arguments.
//!
//! A `CallFuncNamed` site and a `CallMethodMut` site with a
//! `named_spec_idx` (`compiler::method_named_args`) leave the bare VALUES of
//! their literal named arguments on the stack, with `(position, key)` in a
//! [`NamedArgsSpec`](crate::opcode::NamedArgsSpec). A lane that reads the
//! arguments by key consumes them there; every other route builds the Pairs
//! in place first, the same named-flavour Pairs a `MakeNamedArg` would have
//! built, and runs unchanged.

use super::*;

/// The spec a bare `Class.new` reads (no named arguments).
static NO_NAMED_ARGS: crate::opcode::NamedArgsSpec = crate::opcode::NamedArgsSpec::EMPTY;

impl Interpreter {
    /// Replace each out-of-band named value of `spec` among the top `arity`
    /// stack values with its Pair. The key is the spec's `Str` constant,
    /// shared with the Pair (`Value::pair_str_key`), not a copy.
    ///
    /// A value tagged `wrap` takes its `WrapVarRef` now, in the caller's
    /// frame, as the op would have at the argument. At a sub call site
    /// (`method_site` false) the `VarRef` identifies the caller's container,
    /// which the Pair keeps for wrappers and capture parameters. At a method call site the Pair holds the
    /// `VarRef` itself, the lazy Pair `MakeNamedArg { lazy: true }` built,
    /// which the site resolves next (`vm_lazy_named_args`). A `readonly`
    /// value takes the readonly binding container `MakeNamedArg { readonly:
    /// true }` built.
    // Cost: O(n), n = named arguments of the spec; one Pair allocation each.
    pub(super) fn materialize_named_args(
        &mut self,
        code: &CompiledCode,
        spec: &crate::opcode::NamedArgsSpec,
        arity: usize,
        method_site: bool,
    ) {
        let Some(base) = self.stack.len().checked_sub(arity) else {
            return;
        };
        for e in &spec.entries {
            let idx = base + e.pos as usize;
            let Some(slot) = self.stack.get_mut(idx) else {
                continue;
            };
            let mut val = std::mem::replace(slot, Value::NIL);
            if let Some((name_idx, var_slot, upvalue)) = e.wrap {
                self.stack.push(val);
                self.exec_wrap_var_ref_op(
                    code,
                    (name_idx, var_slot, upvalue),
                    method_site,
                    method_site,
                    false,
                );
                val = self.stack.pop().unwrap_or(Value::NIL);
            }
            let val = if e.readonly {
                Value::container_ref(crate::gc::Gc::new(
                    crate::value::ContainerCell::new_readonly_binding(
                        val.deref_container(),
                        crate::ast::ReadonlyKind::Alias,
                    ),
                ))
            } else if !method_site && val.is_varref() {
                if let Some((name, inner, _)) = val.as_varref() {
                    let plain_scalar = name
                        .as_str()
                        .as_bytes()
                        .first()
                        .is_some_and(|b| b.is_ascii_alphabetic() || *b == b'_');
                    if !plain_scalar || self.name_is_readonly_binding(name.as_str()) {
                        inner.clone()
                    } else {
                        self.capture_named_arg_cell(
                            code,
                            name.as_str(),
                            inner.clone(),
                            val.varref_slot(),
                        )
                    }
                } else {
                    val
                }
            } else {
                val
            };
            self.stack[idx] = Value::pair_str_key(&code.constants[e.key_idx as usize], val);
        }
    }

    /// The method-call site at `ip`: build its out-of-band named arguments'
    /// Pairs before anything reads its arguments.
    // Cost: O(1) for a site without out-of-band named arguments; otherwise
    // see `materialize_named_args`.
    #[inline]
    pub(super) fn materialize_method_site_named_args(&mut self, code: &CompiledCode, ip: usize) {
        if let OpCode::CallMethodMut {
            arity,
            named_spec_idx: Some(spec_idx),
            ..
        } = code.ops[ip]
        {
            let spec = &code.named_arg_specs[spec_idx as usize];
            self.materialize_named_args(code, spec, arity as usize, true);
        }
    }

    /// `Class.new(k => v, ...)`, or a constructor's own `self.bless(...)` on
    /// a type object, at a `CallMethodMut` site whose every
    /// argument travels out-of-band: answered by the construction lane from
    /// the spec's keys and the values where they lie on the stack
    /// (`try_ctor_lane_kv_at_site`), so no Pair is built or dropped. `None`, with
    /// nothing changed, when the shape does not fit or the lane declines;
    /// the site then builds the Pairs and runs as before.
    ///
    /// A successful lane call is the whole call: it runs no user code, so
    /// of the site's surroundings (`call_method_mut_site_around`) only the
    /// source line, the `use fatal` argument check and the exit bookkeeping
    /// apply, as for the site cache's kernel lane
    /// (`try_method_site_ic_kernel`).
    // Cost: O(a + n), a = arguments, n = the class's attributes (the
    // construction kernel); O(1) when the shape does not fit.
    pub(super) fn try_method_site_named_ctor(
        &mut self,
        code: &CompiledCode,
        ip: usize,
    ) -> Option<Result<(), RuntimeError>> {
        let OpCode::CallMethodMut {
            name_idx,
            arity,
            target_slot,
            modifier_idx: None,
            quoted: false,
            named_spec_idx,
            arg_sources_idx,
            ..
        } = code.ops[ip]
        else {
            return None;
        };
        let arity = arity as usize;
        // `Class.new` with no arguments at all is the same construction with
        // an empty key set (#22816).
        let spec = match named_spec_idx {
            Some(spec_idx) => &code.named_arg_specs[spec_idx as usize],
            None if arity == 0 && arg_sources_idx.is_none() => &NO_NAMED_ARGS,
            None => return None,
        };
        let method_sym = code.const_sym(name_idx);
        let bless = method_sym == crate::symbol::wk::bless_method();
        if spec.keys.len() != arity
            || !(bless || method_sym == crate::symbol::wk::new_method())
            || target_slot.is_some_and(|slot| code.local_attr_key(slot as usize).is_some())
        {
            return None;
        }
        let target_idx = self.stack.len().checked_sub(arity + 1)?;
        // A tag probe: an instance receiver (`$obj.new(...)`) is not decoded
        // at all.
        let class_sym = self.stack[target_idx].package_symbol()?;
        self.sync_source_line(code, ip);
        let answer = if arity == 0 {
            // No values to read: the stack need not be lent out.
            self.try_ctor_lane_kv_at_site(
                super::vm_method_site_ic::site_key(code, ip),
                class_sym,
                &[],
                &[],
                false,
                bless,
            )
        } else if spec.entries.iter().all(|e| e.wrap.is_none()) {
            // The lane reads the values where they lie: the stack is lent
            // out for the attempt (the construction kernel neither pushes
            // nor pops; it runs no user code) and put back before anything
            // else runs.
            let stack = std::mem::take(&mut self.stack);
            let answer = self.try_ctor_lane_kv_at_site(
                super::vm_method_site_ic::site_key(code, ip),
                class_sym,
                &spec.keys,
                &stack[target_idx + 1..],
                false,
                bless,
            );
            debug_assert!(
                self.stack.is_empty(),
                "the construction lane touched the stack"
            );
            self.stack = stack;
            answer
        } else {
            self.try_named_ctor_with_variables(code, ip, spec, class_sym, target_idx + 1, bless)
        };
        let value = match answer? {
            Ok(value) => value,
            Err(e) => {
                self.record_call_resume_point(code, ip, &e);
                return Some(Err(e));
            }
        };
        self.stack.truncate(target_idx);
        self.stack.push(value);
        self.finish_named_ctor_site(code);
        Some(Ok(()))
    }

    /// [`Self::try_method_site_named_ctor`] for a site whose named values
    /// include lazily travelling variables (`base` is the first argument's
    /// stack index): each takes the value its variable holds now, as the
    /// lazy route gives the constructor (`take_lazy_named_values`), under
    /// that route's own gate on the class (`lazy_named_ctor_candidate`). A
    /// variable that only its cell capture can read declines the whole call.
    // Cost: O(a + n), a = arguments, n = the class's attributes.
    fn try_named_ctor_with_variables(
        &mut self,
        code: &CompiledCode,
        ip: usize,
        spec: &crate::opcode::NamedArgsSpec,
        class_sym: crate::symbol::Symbol,
        base: usize,
        bless: bool,
    ) -> Option<Result<Value, RuntimeError>> {
        const MAX_VALUES: usize = 8;
        if spec.entries.len() > MAX_VALUES
            || (if bless {
                self.caches.bless_lane.is_empty()
            } else {
                self.caches.ctor_lane.is_empty()
            })
            || self.accessor_ref().get()
        {
            return None;
        }
        let mut values: [Value; MAX_VALUES] = std::array::from_fn(|_| Value::NIL);
        for (value, e) in values.iter_mut().zip(&spec.entries) {
            let on_stack = self.stack.get(base + e.pos as usize)?;
            *value = match e.wrap {
                Some((var_name_idx, slot, _)) => self.lazy_named_current_value_of(
                    code,
                    crate::vm::vm_value_helpers::const_str(code, var_name_idx),
                    Some(slot),
                )?,
                None => on_stack.clone(),
            };
        }
        // The site memo keeps the class-level answers, the lazy route's gate
        // on the class among them (`CtorKvSiteMemo::lazy_ok`).
        self.try_ctor_lane_kv_at_site(
            super::vm_method_site_ic::site_key(code, ip),
            class_sym,
            &spec.keys,
            &values[..spec.entries.len()],
            true,
            bless,
        )
    }

    /// The site's exit after the construction lane answered it, as the
    /// kernel lane leaves it: no pending argument sources, rw writebacks or
    /// local updates survive the call. The construction ran no user code,
    /// so each is normally already empty; the emptiness tests are inline so
    /// that common case costs no calls.
    // Cost: O(1) when nothing is pending; otherwise the drains' own cost.
    #[inline]
    fn finish_named_ctor_site(&mut self, code: &CompiledCode) {
        if self.dispatch.pending_call_arg_sources().is_some() {
            self.dispatch.discard_pending_call_arg_sources();
        }
        if !self.dispatch.call_arg_source_slots.is_empty() {
            self.dispatch.call_arg_source_slots.clear();
        }
        if !self.coherence.pending_rw_writeback_sources.is_empty() {
            self.coherence.pending_rw_writeback_sources.clear();
        }
        if !self.coherence.pending_caller_var_writeback.is_empty() {
            self.apply_pending_rw_writeback(code);
        }
        if !self.coherence.pending_local_updates.is_empty() {
            self.drain_pending_local_updates_after_call(code);
        }
    }
}
